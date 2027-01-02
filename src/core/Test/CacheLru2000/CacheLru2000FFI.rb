# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

KVNode = Data.define(:k, :val, :tick, :h, :sz, :l, :r)
TKNode = Data.define(:tick, :key, :h, :l, :r)
Op = Data.define(:is_put, :k, :v)
State = Data.define(:cap, :tick, :by_key, :by_tick, :acc)

def _kv_h(t)
  t.nil? ? 0 : t.h
end

def _kv_sz(t)
  t.nil? ? 0 : t.sz
end

def _kv_mk(k, val, tick, l, r)
  hl = _kv_h(l)
  hr = _kv_h(r)
  KVNode.new(k, val, tick, 1 + (hl > hr ? hl : hr), _kv_sz(l) + 1 + _kv_sz(r), l, r)
end

def _kv_rot_r(n)
  l = n.l
  _kv_mk(l.k, l.val, l.tick, l.l, _kv_mk(n.k, n.val, n.tick, l.r, n.r))
end

def _kv_rot_l(n)
  r = n.r
  _kv_mk(r.k, r.val, r.tick, _kv_mk(n.k, n.val, n.tick, n.l, r.l), r.r)
end

def _kv_bal(k, val, tick, l, r)
  d = _kv_h(l) - _kv_h(r)
  if d > 1
    if _kv_h(l.l) >= _kv_h(l.r)
      return _kv_rot_r(_kv_mk(k, val, tick, l, r))
    end

    return _kv_rot_r(_kv_mk(k, val, tick, _kv_rot_l(l), r))
  end
  if d < -1
    if _kv_h(r.r) >= _kv_h(r.l)
      return _kv_rot_l(_kv_mk(k, val, tick, l, r))
    end

    return _kv_rot_l(_kv_mk(k, val, tick, l, _kv_rot_r(r)))
  end
  _kv_mk(k, val, tick, l, r)
end

def _kv_lookup(t, k)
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

def _kv_insert(t, k, val, tick)
  return _kv_mk(k, val, tick, nil, nil) if t.nil?
  return _kv_bal(t.k, t.val, t.tick, _kv_insert(t.l, k, val, tick), t.r) if k < t.k
  return _kv_bal(t.k, t.val, t.tick, t.l, _kv_insert(t.r, k, val, tick)) if k > t.k

  _kv_mk(k, val, tick, t.l, t.r)
end

def _kv_pop_min(t)
  return [t.k, t.val, t.tick, t.r] if t.l.nil?

  mk, mv, mt, nl = _kv_pop_min(t.l)
  [mk, mv, mt, _kv_bal(t.k, t.val, t.tick, nl, t.r)]
end

def _kv_delete(t, k)
  return nil if t.nil?
  return _kv_bal(t.k, t.val, t.tick, _kv_delete(t.l, k), t.r) if k < t.k
  return _kv_bal(t.k, t.val, t.tick, t.l, _kv_delete(t.r, k)) if k > t.k
  return t.r if t.l.nil?
  return t.l if t.r.nil?

  mk, mv, mt, nr = _kv_pop_min(t.r)
  _kv_bal(mk, mv, mt, t.l, nr)
end

def _tk_h(t)
  t.nil? ? 0 : t.h
end

def _tk_mk(tick, key, l, r)
  hl = _tk_h(l)
  hr = _tk_h(r)
  TKNode.new(tick, key, 1 + (hl > hr ? hl : hr), l, r)
end

def _tk_rot_r(n)
  l = n.l
  _tk_mk(l.tick, l.key, l.l, _tk_mk(n.tick, n.key, l.r, n.r))
end

def _tk_rot_l(n)
  r = n.r
  _tk_mk(r.tick, r.key, _tk_mk(n.tick, n.key, n.l, r.l), r.r)
end

def _tk_bal(tick, key, l, r)
  d = _tk_h(l) - _tk_h(r)
  if d > 1
    if _tk_h(l.l) >= _tk_h(l.r)
      return _tk_rot_r(_tk_mk(tick, key, l, r))
    end

    return _tk_rot_r(_tk_mk(tick, key, _tk_rot_l(l), r))
  end
  if d < -1
    if _tk_h(r.r) >= _tk_h(r.l)
      return _tk_rot_l(_tk_mk(tick, key, l, r))
    end

    return _tk_rot_l(_tk_mk(tick, key, l, _tk_rot_r(r)))
  end
  _tk_mk(tick, key, l, r)
end

def _tk_insert(t, tick, key)
  return _tk_mk(tick, key, nil, nil) if t.nil?
  return _tk_bal(t.tick, t.key, _tk_insert(t.l, tick, key), t.r) if tick < t.tick
  return _tk_bal(t.tick, t.key, t.l, _tk_insert(t.r, tick, key)) if tick > t.tick

  _tk_mk(tick, key, t.l, t.r)
end

def _tk_find_min(t)
  return nil if t.nil?

  c = t
  c = c.l while !c.l.nil?
  c
end

def _tk_pop_min(t)
  return [t.tick, t.key, t.r] if t.l.nil?

  mt, mk, nl = _tk_pop_min(t.l)
  [mt, mk, _tk_bal(t.tick, t.key, nl, t.r)]
end

def _tk_delete(t, tick)
  return nil if t.nil?
  return _tk_bal(t.tick, t.key, _tk_delete(t.l, tick), t.r) if tick < t.tick
  return _tk_bal(t.tick, t.key, t.l, _tk_delete(t.r, tick)) if tick > t.tick
  return t.r if t.l.nil?
  return t.l if t.r.nil?

  mt, mk, nr = _tk_pop_min(t.r)
  _tk_bal(mt, mk, t.l, nr)
end

def _lru_get(k, st)
  found = _kv_lookup(st.by_key, k)
  if found.nil?
    return State.new(st.cap, st.tick, st.by_key, st.by_tick, (st.acc * 3 + 1) % MOD)
  end

  t = st.tick + 1
  by_tick = _tk_insert(_tk_delete(st.by_tick, found.tick), t, k)
  by_key = _kv_insert(st.by_key, k, found.val, t)
  State.new(st.cap, t, by_key, by_tick, (st.acc * 3 + found.val) % MOD)
end

def _lru_put(k, val, st)
  t = st.tick + 1
  found = _kv_lookup(st.by_key, k)
  unless found.nil?
    by_tick = _tk_insert(_tk_delete(st.by_tick, found.tick), t, k)
    by_key = _kv_insert(st.by_key, k, val, t)
    return State.new(st.cap, t, by_key, by_tick, st.acc)
  end

  by_key1 = st.by_key
  by_tick1 = st.by_tick
  if _kv_sz(st.by_key) >= st.cap
    oldest = _tk_find_min(st.by_tick)
    unless oldest.nil?
      by_key1 = _kv_delete(st.by_key, oldest.key)
      by_tick1 = _tk_delete(st.by_tick, oldest.tick)
    end
  end
  State.new(
    st.cap,
    t,
    _kv_insert(by_key1, k, val, t),
    _tk_insert(by_tick1, t, k),
    st.acc
  )
end

def _step_op(st, op)
  op.is_put ? _lru_put(op.k, op.v, st) : _lru_get(op.k, st)
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  ops = Array.new(n0) do |i|
    if i % 3 == 0
      Op.new(true, (i * 37 + 13) % 192, (i * 11 + 5) % 997)
    else
      Op.new(false, (i * 37 + 13) % 192, 0)
    end
  end.freeze

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    seq = lim == n0 ? ops : ops[0, lim]
    final = seq.reduce(State.new(128, 0, nil, nil, 0)) { |st, op| _step_op(st, op) }
    final.acc
  }
end
