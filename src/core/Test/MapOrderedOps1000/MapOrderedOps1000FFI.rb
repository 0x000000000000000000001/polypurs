# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL ordered map);
# preparation is outside the timed action.

AvlNode = Data.define(:k, :v, :l, :r, :h)

def _mk_key(i)
  (i * 7919 + 104729) % 100003
end

def _ht(t)
  t.nil? ? 0 : t.h
end

def _mk(k, v, l, r)
  hl = l.nil? ? 0 : l.h
  hr = r.nil? ? 0 : r.h
  AvlNode.new(k, v, l, r, 1 + (hl > hr ? hl : hr))
end

def _rot_r(n)
  l = n.l
  _mk(l.k, l.v, l.l, _mk(n.k, n.v, l.r, n.r))
end

def _rot_l(n)
  r = n.r
  _mk(r.k, r.v, _mk(n.k, n.v, n.l, r.l), r.r)
end

def _bal(k, v, l, r)
  d = _ht(l) - _ht(r)
  if d > 1
    if _ht(l.l) >= _ht(l.r)
      return _rot_r(_mk(k, v, l, r))
    end
    return _rot_r(_mk(k, v, _rot_l(l), r))
  end
  if d < -1
    if _ht(r.r) >= _ht(r.l)
      return _rot_l(_mk(k, v, l, r))
    end
    return _rot_l(_mk(k, v, l, _rot_r(r)))
  end
  _mk(k, v, l, r)
end

def _ins(t, k, v)
  return AvlNode.new(k, v, nil, nil, 1) if t.nil?

  tk = t.k
  if k < tk
    _bal(tk, t.v, _ins(t.l, k, v), t.r)
  elsif k > tk
    _bal(tk, t.v, t.l, _ins(t.r, k, v))
  else
    _mk(k, v, t.l, t.r)
  end
end

def _lookup(t, k)
  c = t
  while c
    ck = c.k
    if k < ck
      c = c.l
    elsif k > ck
      c = c.r
    else
      return c.v
    end
  end
  0
end

def _pop_min(t)
  return [t.k, t.v, t.r] if t.l.nil?

  mk0, mv0, nl = _pop_min(t.l)
  [mk0, mv0, _bal(t.k, t.v, nl, t.r)]
end

def _del(t, k)
  return nil if t.nil?

  tk = t.k
  if k < tk
    return _bal(tk, t.v, _del(t.l, k), t.r)
  end
  if k > tk
    return _bal(tk, t.v, t.l, _del(t.r, k))
  end
  return t.r if t.l.nil?
  return t.l if t.r.nil?

  mk0, mv0, nr = _pop_min(t.r)
  _bal(mk0, mv0, t.l, nr)
end

def _sum_size(t)
  return [0, 0] if t.nil?

  ls, lc = _sum_size(t.l)
  rs, rc = _sum_size(t.r)
  [ls + t.v + rs, lc + 1 + rc]
end

def makeAction(size)
  pairs = Array.new(size) { |i| [_mk_key(i), i + 1].freeze }.freeze
  queries = Array.new(size) { |i| i.even? ? _mk_key(i) : _mk_key(i + size) }.freeze
  deletes = Array.new(size >> 2) { |i| _mk_key(i * 4) }.freeze

  ->(_count) {
    m0 = pairs.reduce(nil) { |m, kv| _ins(m, kv[0], kv[1]) }
    lsum = queries.reduce(0) { |acc, k| acc + _lookup(m0, k) }
    m1 = deletes.reduce(m0) { |m, k| _del(m, k) }
    rsum, sz = _sum_size(m1)
    lsum + rsum + sz
  }
end
