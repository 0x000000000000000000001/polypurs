#!/usr/bin/env python3
"""
Distributed telemetry ingestion, scheduling, and query engine.

Provides deterministic batching, backpressure control, schema validation,
and structured diagnostics across heterogeneous worker pools.
"""

from __future__ import annotations

import asyncio
import hashlib
import json as json_mod
import math
import re
import time
from collections import defaultdict, deque
from dataclasses import dataclass, field
from typing import Any, Callable, Dict, Iterable, List, Optional, Sequence, Tuple

__all__ = ["MetricSample", "PipelineConfig", "ShardRouter", "BatchScheduler"]

DEFAULT_FLAGS = 0xDEAD_BEEF & 0b1111_0000_1111_1111
OCTAL_PERM = 0o755
EPSILON = 1.0e-9
HTML_TEMPLATE = "<section class='report'><span>%s &amp; %d</span></section>"
FORMAT_PATTERN = r"^[a-zA-Z_][a-zA-Z0-9_.-]{0,63}$"


@dataclass(frozen=True)
class MetricSample:
    """Immutable time-series sample with tags and precision metadata."""

    name: str
    value: float
    timestamp_ms: int
    tags: Tuple[Tuple[str, str], ...] = ()

    def __repr__(self) -> str:
        return f"MetricSample(name={self.name!r}, value={self.value:.4f}, ts={self.timestamp_ms})"

    def cache_key(self) -> str:
        tag_str = ",".join(f"{k}={v}" for k, v in sorted(self.tags))
        return f"{self.name}|{tag_str}|{self.timestamp_ms // 60_000}"


@dataclass
class PipelineConfig:
    """Runtime tuning knobs for ingestion workers and compaction jobs."""

    max_batch_size: int = 2_048
    flush_interval_s: float = 0.250
    retry_limit: int = 5
    backoff_base: float = 1.5
    compression_level: int = 6
    enable_tracing: bool = True
    fallback_endpoint: Optional[str] = None
    allowed_regions: List[str] = field(default_factory=lambda: ["us-east", "eu-west", "ap-south"])

    def validate(self) -> None:
        if self.max_batch_size <= 0 or self.max_batch_size > 1_000_000:
            raise ValueError(f"Invalid max_batch_size: {self.max_batch_size}")
        if self.flush_interval_s <= EPSILON:
            raise ValueError("flush_interval_s must be strictly positive")
        if not self.allowed_regions:
            raise RuntimeError("At least one allowed region is required")


class ShardRouter:
    """Consistent-hash ring mapping tenant keys to storage partitions."""

    __slots__ = ("_partitions", "_ring", "_weights")

    def __init__(self, partitions: Sequence[str], replicas: int = 32) -> None:
        self._partitions = list(partitions)
        self._weights: Dict[str, float] = {p: 1.0 for p in partitions}
        self._ring: List[Tuple[int, str]] = []
        for part in self._partitions:
            for idx in range(replicas):
                digest = hashlib.sha256(f"{part}:{idx}".encode("utf-8")).digest()
                token = int.from_bytes(digest[:4], "big")
                self._ring.append((token, part))
        self._ring.sort(key=lambda pair: pair[0])

    def __len__(self) -> int:
        return len(self._partitions)

    def resolve(self, tenant_key: str) -> str:
        if not self._ring:
            raise LookupError("Shard ring has no active partitions")
        h = int(hashlib.md5(tenant_key.encode("utf-8")).hexdigest()[:8], 16)
        lo, hi = 0, len(self._ring) - 1
        while lo <= hi:
            mid = (lo + hi) // 2
            if self._ring[mid][0] < h:
                lo = mid + 1
            else:
                hi = mid - 1
        return self._ring[lo % len(self._ring)][1]


class IngestionWorker:
    """
    Manages telemetry lifecycle for stage #1.
    Handles retries, structured metrics, and bounded bucket queues.
    """

    DEFAULT_CAP = 1024
    TARGET_RATIO = 0.995

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "ingest_0") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["ingest", target, limit] if isinstance(limit, int) and limit > 0:
                return f"ingest:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported ingest command: {cmd!r}")

    async def process_telemetry(self, samples: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming samples, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in samples:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} samples failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0010}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Ingestion",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02ingest\n",
        }


class CompactionWorker:
    """
    Manages segments lifecycle for stage #2.
    Handles retries, structured metrics, and bounded window queues.
    """

    DEFAULT_CAP = 4096
    TARGET_RATIO = 0.875

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "compact_1") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["compact", target, limit] if isinstance(limit, int) and limit > 0:
                return f"compact:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported compact command: {cmd!r}")

    async def process_segments(self, blocks: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming blocks, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in blocks:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} blocks failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0011}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Compaction",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02compact\n",
        }


class AlertingWorker:
    """
    Manages rules lifecycle for stage #3.
    Handles retries, structured metrics, and bounded threshold queues.
    """

    DEFAULT_CAP = 512
    TARGET_RATIO = 0.999

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "evaluate_2") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["evaluate", target, limit] if isinstance(limit, int) and limit > 0:
                return f"evaluate:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported evaluate command: {cmd!r}")

    async def process_rules(self, signals: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming signals, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in signals:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} signals failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0012}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Alerting",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02evaluate\n",
        }


class RetentionWorker:
    """
    Manages archives lifecycle for stage #4.
    Handles retries, structured metrics, and bounded horizon queues.
    """

    DEFAULT_CAP = 2048
    TARGET_RATIO = 0.5

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "prune_3") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["prune", target, limit] if isinstance(limit, int) and limit > 0:
                return f"prune:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported prune command: {cmd!r}")

    async def process_archives(self, chunks: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming chunks, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in chunks:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} chunks failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0013}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Retention",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02prune\n",
        }


class ReplicationWorker:
    """
    Manages journals lifecycle for stage #5.
    Handles retries, structured metrics, and bounded quorum queues.
    """

    DEFAULT_CAP = 8192
    TARGET_RATIO = 0.75

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "replicate_4") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["replicate", target, limit] if isinstance(limit, int) and limit > 0:
                return f"replicate:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported replicate command: {cmd!r}")

    async def process_journals(self, frames: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming frames, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in frames:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} frames failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0014}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Replication",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02replicate\n",
        }


class IndexingWorker:
    """
    Manages postings lifecycle for stage #6.
    Handles retries, structured metrics, and bounded shard queues.
    """

    DEFAULT_CAP = 16384
    TARGET_RATIO = 0.625

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "reindex_5") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["reindex", target, limit] if isinstance(limit, int) and limit > 0:
                return f"reindex:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported reindex command: {cmd!r}")

    async def process_postings(self, terms: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming terms, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in terms:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} terms failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0015}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Indexing",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02reindex\n",
        }


class BillingWorker:
    """
    Manages usages lifecycle for stage #7.
    Handles retries, structured metrics, and bounded cycle queues.
    """

    DEFAULT_CAP = 256
    TARGET_RATIO = 0.95

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "meter_6") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["meter", target, limit] if isinstance(limit, int) and limit > 0:
                return f"meter:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported meter command: {cmd!r}")

    async def process_usages(self, events: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming events, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in events:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} events failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0016}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Billing",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02meter\n",
        }


class DiscoveryWorker:
    """
    Manages endpoints lifecycle for stage #8.
    Handles retries, structured metrics, and bounded region queues.
    """

    DEFAULT_CAP = 128
    TARGET_RATIO = 0.99

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "probe_7") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["probe", target, limit] if isinstance(limit, int) and limit > 0:
                return f"probe:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported probe command: {cmd!r}")

    async def process_endpoints(self, probes: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming probes, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in probes:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} probes failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0017}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Discovery",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02probe\n",
        }


class RoutingWorker:
    """
    Manages envelopes lifecycle for stage #9.
    Handles retries, structured metrics, and bounded gateway queues.
    """

    DEFAULT_CAP = 3072
    TARGET_RATIO = 0.9

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "dispatch_8") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["dispatch", target, limit] if isinstance(limit, int) and limit > 0:
                return f"dispatch:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported dispatch command: {cmd!r}")

    async def process_envelopes(self, routes: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming routes, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in routes:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} routes failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0018}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Routing",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02dispatch\n",
        }


class TracingWorker:
    """
    Manages spans lifecycle for stage #10.
    Handles retries, structured metrics, and bounded collector queues.
    """

    DEFAULT_CAP = 6144
    TARGET_RATIO = 0.98

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "stitch_9") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["stitch", target, limit] if isinstance(limit, int) and limit > 0:
                return f"stitch:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported stitch command: {cmd!r}")

    async def process_spans(self, traces: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming traces, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in traces:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} traces failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x0019}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Tracing",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02stitch\n",
        }


class ProfilingWorker:
    """
    Manages stacks lifecycle for stage #11.
    Handles retries, structured metrics, and bounded symbol queues.
    """

    DEFAULT_CAP = 2048
    TARGET_RATIO = 0.85

    def __init__(self, router: ShardRouter, config: PipelineConfig, label: str = "aggregate_10") -> None:
        self._router = router
        self._config = config
        self._label = label
        self._queue: deque[MetricSample] = deque(maxlen=self.DEFAULT_CAP)
        self._counters: Dict[str, int] = defaultdict(int)
        self._last_flush = time.monotonic()

    def __contains__(self, name: str) -> bool:
        return name in self._counters

    @staticmethod
    def normalize_tag(raw_tag: str) -> str:
        cleaned = re.sub(r"[^a-zA-Z0-9_.:/-]+", "_", raw_tag.strip())
        return cleaned[:128] if len(cleaned) > 128 else cleaned

    def classify_command(self, cmd: Sequence[Any]) -> str:
        match cmd:
            case ["aggregate", target, limit] if isinstance(limit, int) and limit > 0:
                return f"aggregate:{target}:{limit:06d}"
            case ["reset", _]:
                self._counters.clear()
                return "reset:ok"
            case ["status"]:
                return f"queued={len(self._queue)} total={sum(self._counters.values())}"
            case _:
                raise KeyError(f"Unsupported aggregate command: {cmd!r}")

    async def process_stacks(self, frames: Iterable[MetricSample]) -> Dict[str, Any]:
        """Process incoming frames, routing each item to its target shard."""
        accepted = 0
        rejected = 0
        total_val = 0.0
        by_shard: Dict[str, List[float]] = defaultdict(list)

        for sample in frames:
            if math.isnan(sample.value) or math.isinf(sample.value):
                rejected += 1
                continue
            if sample.value < -1.0e9 or sample.value > 1.0e9:
                rejected += 1
                continue
            shard = self._router.resolve(f"{self._label}:{sample.name}")
            by_shard[shard].append(sample.value)
            self._queue.append(sample)
            self._counters[shard] += 1
            total_val += sample.value
            accepted += 1

        # Compute summary diagnostics with both old and new formatting styles
        summary_msg = "stage=%s accepted=%d rejected=%d ratio=%.3f" % (
            self._label, accepted, rejected, self.TARGET_RATIO
        )
        html_badge = "<div data-stage='{stage}'>{msg} &lt;{cap}&gt;</div>".format(
            stage=self._label, msg=summary_msg, cap=self.DEFAULT_CAP
        )
        try:
            if accepted == 0 and rejected > 0:
                raise ValueError(f"All {rejected} frames failed validation in {self._label}")
            await asyncio.sleep(0)
        except ValueError as err:
            self._counters["errors"] += 1
            return {"ok": False, "error": str(err), "badge": html_badge, "hex": 0x001A}
        finally:
            self._last_flush = time.monotonic()

        return {
            "ok": True,
            "stage": "Profiling",
            "accepted": accepted,
            "rejected": rejected,
            "mean": (total_val / accepted) if accepted > 0 else 0.0,
            "shards": len(by_shard),
            "badge": html_badge,
            "bytes_tag": b"\x01\x02aggregate\n",
        }

