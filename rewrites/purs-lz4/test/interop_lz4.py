#!/usr/bin/env python3
"""Bit-exact bidirectional interoperability test suite vs /opt/homebrew/bin/lz4."""

import argparse
import hashlib
import os
import random
import shutil
import struct
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Optional

LZ4_BIN = "/opt/homebrew/bin/lz4"


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def xxh32_py(data: bytes, seed: int = 0) -> int:
    P1, P2, P3, P4, P5 = 0x9E3779B1, 0x85EBCA77, 0xC2B2AE3D, 0x27D4EB2F, 0x165667B1

    def rotl(x: int, r: int) -> int:
        return ((x << r) | (x >> (32 - r))) & 0xFFFFFFFF

    n = len(data)
    p = 0
    if n >= 16:
        v1 = (seed + P1 + P2) & 0xFFFFFFFF
        v2 = (seed + P2) & 0xFFFFFFFF
        v3 = seed & 0xFFFFFFFF
        v4 = (seed - P1) & 0xFFFFFFFF
        while p <= n - 16:
            k1, k2, k3, k4 = struct.unpack_from("<IIII", data, p)
            v1 = (rotl((v1 + k1 * P2) & 0xFFFFFFFF, 13) * P1) & 0xFFFFFFFF
            v2 = (rotl((v2 + k2 * P2) & 0xFFFFFFFF, 13) * P1) & 0xFFFFFFFF
            v3 = (rotl((v3 + k3 * P2) & 0xFFFFFFFF, 13) * P1) & 0xFFFFFFFF
            v4 = (rotl((v4 + k4 * P2) & 0xFFFFFFFF, 13) * P1) & 0xFFFFFFFF
            p += 16
        h = (rotl(v1, 1) + rotl(v2, 7) + rotl(v3, 12) + rotl(v4, 18)) & 0xFFFFFFFF
    else:
        h = (seed + P5) & 0xFFFFFFFF
    h = (h + n) & 0xFFFFFFFF
    while p + 4 <= n:
        k1 = struct.unpack_from("<I", data, p)[0]
        h = (rotl((h + k1 * P3) & 0xFFFFFFFF, 17) * P4) & 0xFFFFFFFF
        p += 4
    while p < n:
        h = (rotl((h + data[p] * P5) & 0xFFFFFFFF, 11) * P1) & 0xFFFFFFFF
        p += 1
    h ^= h >> 15
    h = (h * P2) & 0xFFFFFFFF
    h ^= h >> 13
    h = (h * P3) & 0xFFFFFFFF
    h ^= h >> 16
    return h


def recompute_hc(frame: bytes) -> bytes:
    b = bytearray(frame)
    flg = b[4]
    hc_pos = 6 + (8 if (flg & 0x08) else 0) + (4 if (flg & 0x01) else 0)
    b[hc_pos] = (xxh32_py(bytes(b[4:hc_pos])) >> 8) & 0xFF
    return bytes(b)


def make_frame_hdr(flg: int, bd: int, csize: Optional[int] = None, dict_id: Optional[int] = None) -> bytes:
    desc = bytearray([flg, bd])
    if csize is not None:
        desc.extend(struct.pack("<Q", csize))
    if dict_id is not None:
        desc.extend(struct.pack("<I", dict_id))
    hc = (xxh32_py(bytes(desc)) >> 8) & 0xFF
    return struct.pack("<I", 0x184D2204) + bytes(desc) + bytes([hc])


def run_cmd(cmd, *, input_bytes=None, check=True):
    return subprocess.run(
        cmd,
        input=input_bytes,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        check=check,
    )


def gen_pattern(rng: random.Random, mode: int, length: int) -> bytes:
    if length == 0:
        return b""
    if mode == 0:
        return rng.randbytes(length)
    if mode == 1:
        alphabet = bytes(rng.sample(range(256), 4))
        return bytes(alphabet[rng.randrange(4)] for _ in range(length))
    if mode == 2:
        # Bursty RLE + random literals
        out = bytearray()
        while len(out) < length:
            if rng.random() < 0.5:
                b = rng.randrange(256)
                run_len = min(length - len(out), rng.randint(1, 300))
                out.extend([b] * run_len)
            else:
                lit_len = min(length - len(out), rng.randint(1, 64))
                out.extend(rng.randbytes(lit_len))
        return bytes(out)
    if mode == 3:
        # Structured JSON/log-like repetitive text
        chunks = [
            b'{"ts":1700000000,"level":"INFO","service":"lz4-codec","msg":"block compressed ok"}\n',
            b'{"ts":1700000001,"level":"WARN","service":"lz4-codec","msg":"hash collision retry"}\n',
            b'{"ts":1700000002,"level":"DEBUG","service":"xxhash32","checksum":"02cc5d05"}\n',
        ]
        out = bytearray()
        while len(out) < length:
            c = rng.choice(chunks)
            out.extend(c)
            if rng.random() < 0.2:
                out.extend(rng.randbytes(rng.randint(1, 20)))
        return bytes(out[:length])
    # Mode 4: Long-distance repeats near 64 KiB boundary
    base = rng.randbytes(min(length, 32768))
    out = bytearray(base)
    while len(out) < length:
        if rng.random() < 0.7 and len(out) >= 32:
            off = rng.randint(1, min(65535, len(out)))
            mlen = min(length - len(out), rng.randint(4, 1024))
            start = len(out) - off
            for k in range(mlen):
                out.append(out[start + k])
        else:
            out.extend(rng.randbytes(min(length - len(out), rng.randint(1, 40))))
    return bytes(out[:length])


class InteropRunner:
    def __init__(self, purs_cmd: list[str], workdir: Path):
        self.purs_cmd = purs_cmd
        self.workdir = workdir
        self.passed = 0
        self.failed = 0

    def record(self, name: str, ok: bool, detail: str = ""):
        if ok:
            self.passed += 1
        else:
            self.failed += 1
            print(f"FAIL: {name}" + (f" ({detail})" if detail else ""), file=sys.stderr)

    def purs_compress(self, src: Path, dst: Path, extra_flags: list[str]):
        cmd = [*self.purs_cmd, "compress", str(src), str(dst), *extra_flags]
        r = run_cmd(cmd, check=False)
        if r.returncode != 0:
            raise RuntimeError(
                f"purs compress failed ({r.returncode}): {r.stdout.decode(errors='replace')} {r.stderr.decode(errors='replace')}"
            )

    def purs_decompress(self, src: Path, dst: Path):
        cmd = [*self.purs_cmd, "decompress", str(src), str(dst)]
        return run_cmd(cmd, check=False)

    def purs_xxh32(self, seed: int, src: Path) -> str:
        cmd = [*self.purs_cmd, "xxh32", str(seed), str(src)]
        r = run_cmd(cmd, check=True)
        return r.stdout.decode().strip().lower()

    def test_bidirectional(
        self,
        name: str,
        payload: bytes,
        purs_flags: list[str],
        lz4_flags: list[str],
        *,
        check_xxh32: bool = False,
    ):
        raw_path = self.workdir / "in.bin"
        purs_lz4_path = self.workdir / "purs.lz4"
        lz4_dec_path = self.workdir / "lz4_dec.bin"
        lz4_comp_path = self.workdir / "ref.lz4"
        purs_dec_path = self.workdir / "purs_dec.bin"

        raw_path.write_bytes(payload)
        expected_sha = sha256_bytes(payload)

        # Direction 1: purs-lz4 compress -> official lz4 -t and lz4 -d
        try:
            self.purs_compress(raw_path, purs_lz4_path, purs_flags)
            r_test = run_cmd([LZ4_BIN, "-t", "-q", str(purs_lz4_path)], check=False)
            if r_test.returncode != 0:
                self.record(f"{name} [purs->lz4 -t]", False, r_test.stderr.decode(errors="replace").strip())
                return
            r_dec = run_cmd([LZ4_BIN, "-d", "-f", "-q", str(purs_lz4_path), str(lz4_dec_path)], check=False)
            if r_dec.returncode != 0:
                self.record(f"{name} [purs->lz4 -d]", False, r_dec.stderr.decode(errors="replace").strip())
                return
            got_sha = sha256_bytes(lz4_dec_path.read_bytes())
            self.record(f"{name} [purs->lz4]", got_sha == expected_sha, f"sha mismatch {got_sha} != {expected_sha}")
        except Exception as e:
            self.record(f"{name} [purs->lz4]", False, str(e))
            return

        # Direction 2: official lz4 compress -> purs-lz4 decompress
        r_ref = run_cmd([LZ4_BIN, "-f", "-q", *lz4_flags, str(raw_path), str(lz4_comp_path)], check=False)
        if r_ref.returncode != 0:
            self.record(f"{name} [lz4 compress]", False, r_ref.stderr.decode(errors="replace").strip())
            return
        r_pdec = self.purs_decompress(lz4_comp_path, purs_dec_path)
        if r_pdec.returncode != 0:
            self.record(
                f"{name} [lz4->purs]",
                False,
                f"rc={r_pdec.returncode} {r_pdec.stdout.decode(errors='replace').strip()} {r_pdec.stderr.decode(errors='replace').strip()}",
            )
            return
        got_sha2 = sha256_bytes(purs_dec_path.read_bytes())
        self.record(f"{name} [lz4->purs]", got_sha2 == expected_sha, f"sha mismatch {got_sha2} != {expected_sha}")

        # Optional xxHash32 verification against lz4's trailing 4-byte content checksum
        if check_xxh32 and "--no-frame-crc" not in lz4_flags:
            ref_frame = lz4_comp_path.read_bytes()
            ref_crc = struct.unpack("<I", ref_frame[-4:])[0]
            ref_hex = f"{ref_crc:08x}"
            got_hex = self.purs_xxh32(0, raw_path)
            self.record(f"{name} [xxh32 vs lz4]", got_hex == ref_hex, f"{got_hex} != {ref_hex}")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--cmd", nargs="+", required=True, help="Command prefix invoking purs-lz4 CLI")
    parser.add_argument("--quick", action="store_true", help="Skip 4.5 MiB frame test (for slow interpreters)")
    args = parser.parse_args()

    if not shutil.which(LZ4_BIN):
        print(f"ERROR: {LZ4_BIN} not found", file=sys.stderr)
        sys.exit(2)

    rng = random.Random(20261225)

    with tempfile.TemporaryDirectory(prefix="purs-lz4-interop-") as td:
        runner = InteropRunner(args.cmd, Path(td))

        # Category A: Empty + every length 1..32 (33 vectors)
        for n in range(0, 33):
            payload = bytes(((i * 37 + n) & 0xFF) for i in range(n))
            runner.test_bidirectional(
                f"small-{n}",
                payload,
                [],
                ["-1"],
                check_xxh32=(n in (0, 1, 4, 15, 16, 17, 32)),
            )

        # Category B: Overlapping RLE & small-offset patterns (12 vectors)
        overlap_specs = [
            ("rle-off1-1000", b"A" * 1000, [], ["-1"]),
            ("rle-off1-65536", b"\x00" * 65536, ["--hc", "9"], ["-9"]),
            ("off2-4096", b"AB" * 2048, [], ["-1"]),
            ("off3-3000", b"ABC" * 1000, [], ["-1"]),
            ("off4-4096", b"ABCD" * 1024, ["--hc", "6"], ["-6"]),
            ("off5-5000", b"12345" * 1000, [], ["-1"]),
            ("off7-7000", b"1234567" * 1000, [], ["-1"]),
            ("off8-8000", b"ABCDEFGH" * 1000, ["--hc", "9"], ["-9"]),
            ("off15-4500", bytes(range(15)) * 300, [], ["-1"]),
            ("off16-4800", bytes(range(16)) * 300, [], ["-1"]),
            ("off17-5100", bytes(range(17)) * 300, ["--hc", "9"], ["-9"]),
            ("off255-10200", bytes(range(255)) * 40, [], ["-1"]),
        ]
        for name, data, pf, lf in overlap_specs:
            runner.test_bidirectional(name, data, pf, lf)

        # Category C: Extended literal & match length boundaries (10 vectors)
        for lit_len in [14, 15, 16, 269, 270, 271, 525]:
            payload = rng.randbytes(lit_len) + (b"Z" * 80)
            runner.test_bidirectional(f"extlit-{lit_len}", payload, [], ["-1"])
        for match_len in [18, 273, 1500]:
            payload = b"X" + (b"X" * match_len) + b"1234567890"
            runner.test_bidirectional(f"extmatch-{match_len}", payload, [], ["-1"])

        # Category D: Incompressible random data (8 vectors)
        for sz in [64, 512, 4096, 65535, 65536, 65537, 131072, 200000]:
            payload = rng.randbytes(sz)
            runner.test_bidirectional(f"random-{sz}", payload, ["--block-size", "64k", "--block-checksum"], ["-1", "-B4", "-BX"])

        # Category E: Full LZ4 Frame flag matrix (16 vectors)
        matrix_payload = gen_pattern(rng, 3, 160000)
        flag_matrix = [
            ("B4-BI-fast", ["--block-size", "64k", "--independent"], ["-1", "-B4", "-BI"]),
            ("B4-BD-fast", ["--block-size", "64k", "--dependent"], ["-1", "-B4", "-BD"]),
            ("B4-BI-BX", ["--block-size", "64k", "--independent", "--block-checksum"], ["-1", "-B4", "-BI", "-BX"]),
            ("B4-BD-BX", ["--block-size", "64k", "--dependent", "--block-checksum"], ["-1", "-B4", "-BD", "-BX"]),
            ("B4-BD-BX-CS-noCRC", ["--block-size", "64k", "--dependent", "--block-checksum", "--content-size", "--no-content-checksum"], ["-1", "-B4", "-BD", "-BX", "--content-size", "--no-frame-crc"]),
            ("B5-BI-CS", ["--block-size", "256k", "--independent", "--content-size"], ["-1", "-B5", "-BI", "--content-size"]),
            ("B5-BD-BX-CS", ["--block-size", "256k", "--dependent", "--block-checksum", "--content-size"], ["-1", "-B5", "-BD", "-BX", "--content-size"]),
            ("B6-BI-fast", ["--block-size", "1m", "--independent"], ["-1", "-B6", "-BI"]),
            ("B6-BD-noCRC", ["--block-size", "1m", "--dependent", "--no-content-checksum"], ["-1", "-B6", "-BD", "--no-frame-crc"]),
            ("B7-BI-default", ["--block-size", "4m", "--independent"], ["-1", "-B7", "-BI"]),
            ("B7-BD-BX-CS", ["--block-size", "4m", "--dependent", "--block-checksum", "--content-size"], ["-1", "-B7", "-BD", "-BX", "--content-size"]),
            ("B4-BI-HC3", ["--block-size", "64k", "--hc", "3"], ["-3", "-B4", "-BI"]),
            ("B4-BD-HC6", ["--block-size", "64k", "--dependent", "--hc", "6"], ["-6", "-B4", "-BD"]),
            ("B5-BD-HC9", ["--block-size", "256k", "--dependent", "--block-checksum", "--content-size", "--hc", "9"], ["-9", "-B5", "-BD", "-BX", "--content-size"]),
            ("B7-BI-HC12", ["--block-size", "4m", "--hc", "12"], ["-12", "-B7", "-BI"]),
            ("B4-BD-dep-repeat", ["--block-size", "64k", "--dependent", "--block-checksum", "--content-size"], ["-1", "-B4", "-BD", "-BX", "--content-size"]),
        ]
        for idx, (name, pf, lf) in enumerate(flag_matrix):
            data = matrix_payload
            if name == "B4-BD-dep-repeat":
                p65k = rng.randbytes(65535)
                data = p65k + p65k + p65k[:20000]
            runner.test_bidirectional(f"matrix-{name}", data, pf, lf, check_xxh32=(idx == 0))

        # Category F: Multi-block >4 MiB frames (4.5 MiB = 4,718,592 bytes)
        if not args.quick:
            big_size = 4 * 1024 * 1024 + 512 * 1024  # 4.5 MiB
            big_chunk = gen_pattern(rng, 3, 256 * 1024) + rng.randbytes(64 * 1024)
            big_payload = (big_chunk * (big_size // len(big_chunk) + 1))[:big_size]
            runner.test_bidirectional(
                "big-4.5MiB-B7-BI-BX-CS",
                big_payload,
                ["--block-size", "4m", "--independent", "--block-checksum", "--content-size"],
                ["-1", "-B7", "-BI", "-BX", "--content-size"],
                check_xxh32=True,
            )
            runner.test_bidirectional(
                "big-4.5MiB-B7-BD",
                big_payload,
                ["--block-size", "4m", "--dependent", "--content-size"],
                ["-1", "-B7", "-BD", "--content-size"],
            )
            runner.test_bidirectional(
                "big-4.5MiB-B4-72blocks-BD-BX",
                big_payload,
                ["--block-size", "64k", "--dependent", "--block-checksum"],
                ["-1", "-B4", "-BD", "-BX"],
            )

        # Category G: Concatenated frames + Skippable frames
        p1 = b"Frame One: " + rng.randbytes(1024)
        p2 = b"Frame Two: " + (b"REPEATED_DATA_" * 200)
        f1_in = Path(td) / "c1.bin"
        f2_in = Path(td) / "c2.bin"
        f1_lz4 = Path(td) / "c1.lz4"
        f2_lz4 = Path(td) / "c2.lz4"
        f1_in.write_bytes(p1)
        f2_in.write_bytes(p2)
        run_cmd([LZ4_BIN, "-f", "-q", "-1", str(f1_in), str(f1_lz4)])
        runner.purs_compress(f2_in, f2_lz4, ["--block-size", "64k", "--block-checksum", "--content-size"])
        skip_frame = struct.pack("<II", 0x184D2A50, 7) + b"SKIPME!"
        skip_empty = struct.pack("<II", 0x184D2A5F, 0)
        concat_path = Path(td) / "concat.lz4"
        concat_path.write_bytes(skip_empty + f1_lz4.read_bytes() + skip_frame + f2_lz4.read_bytes())
        expected_concat_sha = sha256_bytes(p1 + p2)

        dec_ref_concat = Path(td) / "concat_ref.bin"
        dec_purs_concat = Path(td) / "concat_purs.bin"
        run_cmd([LZ4_BIN, "-d", "-f", "-q", str(concat_path), str(dec_ref_concat)])
        r_p = runner.purs_decompress(concat_path, dec_purs_concat)
        runner.record("concat+skippable [lz4 -d]", sha256_bytes(dec_ref_concat.read_bytes()) == expected_concat_sha)
        runner.record(
            "concat+skippable [purs decompress]",
            r_p.returncode == 0 and sha256_bytes(dec_purs_concat.read_bytes()) == expected_concat_sha,
        )

        # Category H: Corrupt / truncated frames (with recomputed valid HC where testing non-HC checks!)
        # MUST fail on both purs-lz4 and lz4 -d.
        good_in = Path(td) / "good.bin"
        good_lz4 = Path(td) / "good.lz4"
        good_in.write_bytes(b"Corrupt frame verification payload " * 10)
        runner.purs_compress(good_in, good_lz4, ["--block-size", "64k", "--block-checksum", "--content-size"])
        good_bytes = bytearray(good_lz4.read_bytes())

        # Also build a frame with blockChecksum=true and contentChecksum=false so flipping block CRC alone is tested.
        nocrc_lz4 = Path(td) / "nocrc_bx.lz4"
        runner.purs_compress(
            good_in,
            nocrc_lz4,
            ["--block-size", "64k", "--block-checksum", "--no-content-checksum"],
        )
        nocrc_bytes = bytearray(nocrc_lz4.read_bytes())
        nocrc_bad_blk_crc = bytearray(nocrc_bytes)
        nocrc_bad_blk_crc[-8] ^= 0x01  # flip block checksum itself (before 4-byte EndMark)

        def mutate(idx: int, xor_mask: int, *, fix_hc: bool = False) -> bytes:
            b = bytearray(good_bytes)
            b[idx] ^= xor_mask
            return recompute_hc(bytes(b)) if fix_hc else bytes(b)

        bad_bd_code = bytearray(good_bytes)
        bad_bd_code[5] = 0x20
        bad_bd_code_valid_hc = recompute_hc(bytes(bad_bd_code))

        # BlockTooLarge: 64K frame with blkSize = 65537
        blk_too_large = make_frame_hdr(0x60, 0x40) + struct.pack("<I", 65537) + b"\x00" * 16

        # Independent (-BI) block 2 referencing block 1
        blk1_lit = bytes([0xA0]) + bytes(range(65, 75))
        blk2_ref = bytes([0x00, 10, 0, 0x50, 1, 2, 3, 4, 5])
        indep_cross_ref = (
            make_frame_hdr(0x60, 0x40)
            + struct.pack("<I", len(blk1_lit))
            + blk1_lit
            + struct.pack("<I", len(blk2_ref))
            + blk2_ref
            + struct.pack("<I", 0)
        )

        # Match followed by only 4 trailing literals (violates LASTLITERALS=5)
        short_trail_blk = bytes([0x10, 65, 1, 0, 0x40, 1, 2, 3, 4])
        short_trail_frame = (
            make_frame_hdr(0x60, 0x40)
            + struct.pack("<I", len(short_trail_blk))
            + short_trail_blk
            + struct.pack("<I", 0)
        )

        corrupt_cases = [
            ("empty-file", b""),
            ("trunc-magic", bytes(good_bytes[:3])),
            ("bad-magic", mutate(0, 0xFF)),
            ("bad-flg-version-valid-hc", mutate(4, 0xC0, fix_hc=True)),
            ("bad-flg-reserved-valid-hc", mutate(4, 0x02, fix_hc=True)),
            ("bad-bd-reserved-valid-hc", mutate(5, 0x80, fix_hc=True)),
            ("bad-bd-sizecode-valid-hc", bad_bd_code_valid_hc),
            ("bad-header-crc", mutate(14, 0x01)),
            ("bad-block-crc-nocrc", bytes(nocrc_bad_blk_crc)),
            ("bad-content-crc", mutate(len(good_bytes) - 1, 0x01)),
            ("trunc-end", bytes(good_bytes[:-2])),
            ("bad-content-size-valid-hc", mutate(6, 0x01, fix_hc=True)),
            ("block-too-large", blk_too_large),
            ("indep-cross-block-ref", indep_cross_ref),
            ("match-trailing-4lits", short_trail_frame),
        ]
        corrupt_path = Path(td) / "corrupt.lz4"
        corrupt_out = Path(td) / "corrupt.out"
        for cname, cbytes in corrupt_cases:
            corrupt_path.write_bytes(cbytes)
            rp = runner.purs_decompress(corrupt_path, corrupt_out)
            # Note: empty file is accepted by some lz4 versions as 0 bytes, check purs rejects all malformed frames
            runner.record(f"corrupt-{cname} [purs rejects]", rp.returncode != 0, "expected non-zero exit")
            if cname != "empty-file":
                rl = run_cmd([LZ4_BIN, "-d", "-f", "-q", str(corrupt_path), str(corrupt_out)], check=False)
                runner.record(f"corrupt-{cname} [lz4 rejects]", rl.returncode != 0, "expected lz4 reject")

        # Multi-block unaligned [5, 7, 11, 20, 1] frame with content checksum (exercises updateSTSlice ms>0)
        unaligned_parts = [b"HELLO", b"WORLD!!", b"UNALIGNED11", b"TWENTY_BYTES_PAYLOAD", b"*"]
        unaligned_full = b"".join(unaligned_parts)
        unaligned_frame = bytearray(make_frame_hdr(0x64, 0x40))
        for part in unaligned_parts:
            unaligned_frame.extend(struct.pack("<I", len(part) | 0x80000000))
            unaligned_frame.extend(part)
        unaligned_frame.extend(struct.pack("<II", 0, xxh32_py(unaligned_full)))
        unaligned_path = Path(td) / "unaligned.lz4"
        unaligned_path.write_bytes(bytes(unaligned_frame))
        unaligned_ref = Path(td) / "unaligned_ref.bin"
        unaligned_purs = Path(td) / "unaligned_purs.bin"
        r_ul = run_cmd([LZ4_BIN, "-d", "-f", "-q", str(unaligned_path), str(unaligned_ref)], check=False)
        r_up = runner.purs_decompress(unaligned_path, unaligned_purs)
        runner.record("unaligned-multiblock [lz4 -d]", r_ul.returncode == 0 and unaligned_ref.read_bytes() == unaligned_full)
        runner.record("unaligned-multiblock [purs]", r_up.returncode == 0 and unaligned_purs.read_bytes() == unaligned_full)

        # Category J: CLI subcommands (compress-block, decompress-block, unsigned xxh32 seeds, unknown cmd/flags, bench guards)
        blk_in = Path(td) / "blk_in.bin"
        blk_comp = Path(td) / "blk.lz4b"
        blk_dec = Path(td) / "blk_dec.bin"
        for bname, bpayload, bflags in [
            ("empty", b"", []),
            ("small", b"Hello LZ4 raw block CLI!", []),
            ("rep-fast", b"ALPHA_BETA_GAMMA_0123456789_" * 200, []),
            ("rep-hc", b"ALPHA_BETA_GAMMA_0123456789_" * 200, ["--hc"]),
            ("rep-hc9", b"ALPHA_BETA_GAMMA_0123456789_" * 200, ["--hc", "9"]),
        ]:
            blk_in.write_bytes(bpayload)
            rc1 = run_cmd([*runner.purs_cmd, "compress-block", str(blk_in), str(blk_comp), *bflags], check=False)
            rc2 = run_cmd(
                [*runner.purs_cmd, "decompress-block", str(blk_comp), str(blk_dec), str(len(bpayload) + 64)],
                check=False,
            )
            ok = rc1.returncode == 0 and rc2.returncode == 0 and blk_dec.read_bytes() == bpayload
            runner.record(f"cli-block-{bname}", ok, f"rc1={rc1.returncode} rc2={rc2.returncode}")

        # Negative CLI edge cases: unknown subcommand, unknown flag, negative maxSize, unsigned xxh32 seeds, bad bench args
        r_bogus_cmd = run_cmd([*runner.purs_cmd, "bogus"], check=False)
        runner.record("cli-unknown-cmd-nonzero", r_bogus_cmd.returncode != 0, f"rc={r_bogus_cmd.returncode}")

        r_help = run_cmd([*runner.purs_cmd, "--help"], check=False)
        runner.record("cli-help-zero", r_help.returncode == 0, f"rc={r_help.returncode}")

        r_bogus_blk_flag = run_cmd([*runner.purs_cmd, "compress-block", str(blk_in), str(blk_comp), "--bogus"], check=False)
        runner.record("cli-compress-block-bogus-flag", r_bogus_blk_flag.returncode != 0, f"rc={r_bogus_blk_flag.returncode}")

        r_neg_max = run_cmd([*runner.purs_cmd, "decompress-block", str(blk_comp), str(blk_dec), "-1"], check=False)
        runner.record("cli-decompress-block-neg-max", r_neg_max.returncode != 0, f"rc={r_neg_max.returncode}")

        hw_path = Path(td) / "hw.bin"
        hw_path.write_bytes(b"hello world")
        r_u32_seed = run_cmd([*runner.purs_cmd, "xxh32", "2654435761", str(hw_path)], check=False)
        runner.record(
            "cli-xxh32-unsigned-seed",
            r_u32_seed.returncode == 0 and r_u32_seed.stdout.decode().strip().lower() == "04c83a2f",
            f"rc={r_u32_seed.returncode} out={r_u32_seed.stdout.decode().strip()}",
        )
        r_hex_seed = run_cmd([*runner.purs_cmd, "xxh32", "0x9E3779B1", str(hw_path)], check=False)
        runner.record(
            "cli-xxh32-hex-seed",
            r_hex_seed.returncode == 0 and r_hex_seed.stdout.decode().strip().lower() == "04c83a2f",
            f"rc={r_hex_seed.returncode} out={r_hex_seed.stdout.decode().strip()}",
        )
        r_bad_seed = run_cmd([*runner.purs_cmd, "xxh32", "4294967296", str(hw_path)], check=False)
        runner.record("cli-xxh32-overflow-seed", r_bad_seed.returncode != 0, f"rc={r_bad_seed.returncode}")

        r_bench_neg = run_cmd([*runner.purs_cmd, "bench", "-1", "1", "1"], check=False)
        runner.record("cli-bench-neg-size", r_bench_neg.returncode != 0, f"rc={r_bench_neg.returncode}")
        r_bench_zero = run_cmd([*runner.purs_cmd, "bench", "0", "1", "1"], check=False)
        runner.record(
            "cli-bench-zero-size",
            r_bench_zero.returncode == 0 and "BENCH OK size=0" in r_bench_zero.stdout.decode(),
            f"rc={r_bench_zero.returncode} out={r_bench_zero.stdout.decode().strip()}",
        )

        # Category I: 40 seeded fuzz vectors against lz4 -d and lz4 -c
        for i in range(40):
            mode = i % 5
            size = rng.choice([1, 5, 12, 13, 17, 64, 255, 513, 2048, 8192, 32768, 65536, 70000, 140000])
            payload = gen_pattern(rng, mode, size)
            bs_pair = rng.choice([("64k", "-B4"), ("256k", "-B5"), ("1m", "-B6")])
            dep = rng.choice([False, True])
            bx = rng.choice([False, True])
            nocrc = rng.choice([False, True])
            csize = rng.choice([False, True])
            hc = (i % 8 == 0)

            pf = ["--block-size", bs_pair[0]]
            lf = [bs_pair[1]]
            if dep:
                pf.append("--dependent")
                lf.append("-BD")
            else:
                pf.append("--independent")
                lf.append("-BI")
            if bx:
                pf.append("--block-checksum")
                lf.append("-BX")
            if nocrc:
                pf.append("--no-content-checksum")
                lf.append("--no-frame-crc")
            if csize:
                pf.append("--content-size")
                lf.append("--content-size")
            if hc:
                pf.extend(["--hc", "6"])
                lf.append("-6")
            else:
                lf.append("-1")

            runner.test_bidirectional(f"fuzz-{i:02d}-m{mode}-n{size}", payload, pf, lf)

    print(f"INTEROP passed={runner.passed} failed={runner.failed}")
    if runner.failed > 0:
        sys.exit(1)


if __name__ == "__main__":
    main()
