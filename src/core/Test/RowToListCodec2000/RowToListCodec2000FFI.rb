# frozen_string_literal: true

# FP-style native Ruby implementation (immutable nested records & field codecs); preparation is outside the timed action.

Flags = Data.define(:active, :priority, :has_bonus, :bonus)
Metrics = Data.define(:score, :delta, :cap)
Payload = Data.define(:id, :flags, :metrics, :tag)

def _hash_int(x)
  (x * 31 + 17) % 1_000_003
end

def _hash_bool(b)
  b ? 1231 : 1237
end

def _hash_maybe(has, v)
  has ? (_hash_int(v) * 3 + 11) % 1_000_003 : 7
end

def _combine(h_tail, key_len, field_hash)
  h_head = (key_len * 131 + field_hash) % 1_000_003
  (h_tail * 37 + h_head) % 1_000_003
end

def _hash_flags(f)
  h = 17
  h = _combine(h, "priority".length, _hash_int(f.priority))
  h = _combine(h, "bonus".length, _hash_maybe(f.has_bonus, f.bonus))
  _combine(h, "active".length, _hash_bool(f.active))
end

def _hash_metrics(m)
  h = 17
  h = _combine(h, "score".length, _hash_int(m.score))
  h = _combine(h, "delta".length, _hash_int(m.delta))
  _combine(h, "cap".length, _hash_int(m.cap))
end

def _hash_payload(p)
  h = 17
  h = _combine(h, "tag".length, _hash_int(p.tag))
  h = _combine(h, "metrics".length, _hash_metrics(p.metrics))
  h = _combine(h, "id".length, _hash_int(p.id))
  _combine(h, "flags".length, _hash_flags(p.flags))
end

def _step_int(d, x)
  (x + d + 3) % 1_000_003
end

def _step_bool(d, b)
  (d % 2) == 1 ? !b : b
end

def _step_maybe(d, has, v)
  return [true, d % 97] unless has
  return [false, 0] if ((v + d) % 7) == 0

  [true, (v + d + 5) % 251]
end

def _step_payload(d, cur)
  has_b, b_val = _step_maybe(d, cur.flags.has_bonus, cur.flags.bonus)
  Payload.new(
    id: _step_int(d, cur.id),
    flags: Flags.new(
      active: _step_bool(d, cur.flags.active),
      priority: _step_int(d, cur.flags.priority),
      has_bonus: has_b,
      bonus: b_val
    ),
    metrics: Metrics.new(
      score: _step_int(d, cur.metrics.score),
      delta: _step_int(d, cur.metrics.delta),
      cap: _step_int(d, cur.metrics.cap)
    ),
    tag: _step_int(d, cur.tag)
  )
end

def makeAction(_size)
  p0 = Payload.new(
    id: 11,
    flags: Flags.new(active: true, priority: 5, has_bonus: true, bonus: 19),
    metrics: Metrics.new(score: 42, delta: 9, cap: 500),
    tag: 3
  )
  ->(n) do
    _, acc = (0...n).reduce([p0, 0]) do |(cur, acc_in), i|
      d = (i * 5 + 1) % 53
      nxt = _step_payload(d, cur)
      same = cur == nxt ? 1 : 0
      h = _hash_payload(nxt)
      [nxt, (acc_in + h + same) % 1_000_003]
    end
    acc
  end
end
