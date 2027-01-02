# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

KNode = Data.define(:k, :val, :freq, :tick, :h, :sz, :l, :r)
RNode = Data.define(:freq, :tick, :key, :h, :l, :r)
Op = Data.define(:is_put, :k, :v)
State = Data.define(:cap, :tick, :by_key, :by_rank, :acc)

def _kn_h(t)
  t.nil? ? 0 : t.h
end

def _kn_sz(t)
  t.nil? ? 0 : t.sz
end

def _kn_mk(k, val, freq, tick, l, r)
  hl = _kn_h(l)
  hr = _kn_h(r)
  KNode.new(k, val, freq, tick, 1 + (hl > hr ? hl : hr), _kn_sz(l) + 1 + _kn_sz(r), l, r)
end

def _kn_rot_r(n)
  l = n.l
  _kn_mk(l.k, l.val, l.freq, l.tick, l.l, _kn_mk(n.k, n.val, n.freq, n.tick, l.r, n.r))
end

def _kn_rot_l(n)
  r = n.r
  _kn_mk(r.k, r.val, r.freq, r.tick, _kn_mk(n.k, n.val, n.freq, n.tick, n.l, r.l), r.r)
end

def _kn_bal(k, val, freq, tick, l, r)
  d = _kn_h(l) - _kn_h(r)
  if d > 1
    if _kn_h(l.l) >= _kn_h(l.r)
      return _kn_rot_r(_kn_mk(k, val, freq, tick, l, r))
    end

    return _kn_rot_r(_kn_mk(k, val, freq, tick, _kn_rot_l(l), r))
  end
  if d < -1
    if _kn_h(r.r) >= _kn_h(r.l)
      return _kn_rot_l(_kn_mk(k, val, freq, tick, l, r))
    end

    return _kn_rot_l(_kn_mk(k, val, freq, tick, l, _kn_rot_r(r)))
  end
  _kn_mk(k, val, freq, tick, l, r)
end

def _kn_lookup(t, k)
  c = t
  while !c.nil?
    if k < c.k
      c = c.l
    elsif k > c.k
      c = c.r
    else
      return c
    end
  end
  nil
end

def _kn_insert(t, k, val, freq, tick)
  return _kn_mk(k, val, freq, tick, nil, nil) if t.nil?
  return _kn_bal(t.k, t.val, t.freq, t.tick, _kn_insert(t.l, k, val, freq, tick), t.r) if k < t.k
  return _kn_bal(t.k, t.val, t.freq, t.tick, t.l, _kn_insert(t.r, k, val, freq, tick)) if k > t.k

  _kn_mk(k, val, freq, tick, t.l, t.r)
end

def _kn_pop_min(t)
  return [t.k, t.val, t.freq, t.tick, t.r] if t.l.nil?

  mk, mv, mf, mt, nl = _kn_pop_min(t.l)
  [mk, mv, mf, mt, _kn_bal(t.k, t.val, t.freq, t.tick, nl, t.r)]
end

def _kn_delete(t, k)
  return nil if t.nil?
  return _kn_bal(t.k, t.val, t.freq, t.tick, _kn_delete(t.l, k), t.r) if k < t.k
  return _kn_bal(t.k, t.val, t.freq, t.tick, t.l, _kn_delete(t.r, k)) if k > t.k
  return t.r if t.l.nil?
  return t.l if t.r.nil?

  mk, mv, mf, mt, nr = _kn_pop_min(t.r)
  _kn_bal(mk, mv, mf, mt, t.l, nr)
end

def _rn_h(t)
  t.nil? ? 0 : t.h
end

def _rn_mk(freq, tick, key, l, r)
  hl = _rn_h(l)
  hr = _rn_h(r)
  RNode.new(freq, tick, key, 1 + (hl > hr ? hl : hr), l, r)
end

def _rn_rot_r(n)
  l = n.l
  _rn_mk(l.freq, l.tick, l.key, l.l, _rn_mk(n.freq, n.tick, n.key, l.r, n.r))
end

def _rn_rot_l(n)
  r = n.r
  _rn_mk(r.freq, r.tick, r.key, _rn_mk(n.freq, n.tick, n.key, n.l, r.l), r.r)
end

def _rn_bal(freq, tick, key, l, r)
  d = _rn_h(l) - _rn_h(r)
  if d > 1
    if _rn_h(l.l) >= _rn_h(l.r)
      return _rn_rot_r(_rn_mk(freq, tick, key, l, r))
    end

    return _rn_rot_r(_rn_mk(freq, tick, key, _rn_rot_l(l), r))
  end
  if d < -1
    if _rn_h(r.r) >= _rn_h(r.l)
      return _rn_rot_l(_rn_mk(freq, tick, key, l, r))
    end

    return _rn_rot_l(_rn_mk(freq, tick, key, l, _rn_rot_r(r)))
  end
  _rn_mk(freq, tick, key, l, r)
end

def _rn_insert(t, freq, tick, key)
  return _rn_mk(freq, tick, key, nil, nil) if t.nil?

  if freq < t.freq || (freq == t.freq && tick < t.tick)
    return _rn_bal(t.freq, t.tick, t.key, _rn_insert(t.l, freq, tick, key), t.r)
  end
  if freq > t.freq || (freq == t.freq && tick > t.tick)
    return _rn_bal(t.freq, t.tick, t.key, t.l, _rn_insert(t.r, freq, tick, key))
  end

  _rn_mk(freq, tick, key, t.l, t.r)
end

def _rn_find_min(t)
  return nil if t.nil?

  c = t
  c = c.l while !c.l.nil?
  c
end

def _rn_pop_min(t)
  return [t.freq, t.tick, t.key, t.r] if t.l.nil?

  mf, mt, mk, nl = _rn_pop_min(t.l)
  [mf, mt, mk, _rn_bal(t.freq, t.tick, t.key, nl, t.r)]
end

def _rn_delete(t, freq, tick)
  return nil if t.nil?

  if freq < t.freq || (freq == t.freq && tick < t.tick)
    return _rn_bal(t.freq, t.tick, t.key, _rn_delete(t.l, freq, tick), t.r)
  end
  if freq > t.freq || (freq == t.freq && tick > t.tick)
    return _rn_bal(t.freq, t.tick, t.key, t.l, _rn_delete(t.r, freq, tick))
  end
  return t.r if t.l.nil?
  return t.l if t.r.nil?

  mf, mt, mk, nr = _rn_pop_min(t.r)
  _rn_bal(mf, mt, mk, t.l, nr)
end

def _lfu_get(k, st)
  e = _kn_lookup(st.by_key, k)
  if e.nil?
    return State.new(st.cap, st.tick, st.by_key, st.by_rank, (st.acc * 5 + 1) % MOD)
  end

  t = st.tick + 1
  f = e.freq + 1
  by_rank = _rn_insert(_rn_delete(st.by_rank, e.freq, e.tick), f, t, k)
  by_key = _kn_insert(st.by_key, k, e.val, f, t)
  State.new(st.cap, t, by_key, by_rank, (st.acc * 5 + e.val) % MOD)
end

def _lfu_put(k, val, st)
  t = st.tick + 1
  e = _kn_lookup(st.by_key, k)
  unless e.nil?
    f = e.freq + 1
    by_rank = _rn_insert(_rn_delete(st.by_rank, e.freq, e.tick), f, t, k)
    by_key = _kn_insert(st.by_key, k, val, f, t)
    return State.new(st.cap, t, by_key, by_rank, st.acc)
  end

  by_key1 = st.by_key
  by_rank1 = st.by_rank
  if _kn_sz(st.by_key) >= st.cap
    min_node = _rn_find_min(st.by_rank)
    unless min_node.nil?
      by_key1 = _kn_delete(st.by_key, min_node.key)
      by_rank1 = _rn_delete(st.by_rank, min_node.freq, min_node.tick)
    end
  end
  State.new(
    st.cap,
    t,
    _kn_insert(by_key1, k, val, 1, t),
    _rn_insert(by_rank1, 1, t, k),
    st.acc
  )
end

def _step_op(st, op)
  op.is_put ? _lfu_put(op.k, op.v, st) : _lfu_get(op.k, st)
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  ops = Array.new(n0) do |i|
    if i % 3 == 0
      Op.new(true, (i * 29 + 7) % 180, (i * 13 + 3) % 997)
    else
      Op.new(false, (i * 29 + 7) % 180, 0)
    end
  end.freeze

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    seq = lim == n0 ? ops : ops[0, lim]
    final = seq.reduce(State.new(128, 0, nil, nil, 0)) { |st, op| _step_op(st, op) }
    final.acc
  }
end
