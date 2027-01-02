# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL map and leftist min-heap);
# preparation is outside the timed action.

INF = 1_000_000_000

AvlNode = Data.define(:k, :v, :l, :r, :h)
HeapNode = Data.define(:rk, :d, :u, :l, :r)

def _ht(t)
  t.nil? ? 0 : t.h
end

def _mk_map(k, v, l, r)
  hl = l.nil? ? 0 : l.h
  hr = r.nil? ? 0 : r.h
  AvlNode.new(k: k, v: v, l: l, r: r, h: 1 + (hl > hr ? hl : hr))
end

def _rot_r(n)
  l = n.l
  _mk_map(l.k, l.v, l.l, _mk_map(n.k, n.v, l.r, n.r))
end

def _rot_l(n)
  r = n.r
  _mk_map(r.k, r.v, _mk_map(n.k, n.v, n.l, r.l), r.r)
end

def _bal(k, v, l, r)
  d = _ht(l) - _ht(r)
  if d > 1
    return _rot_r(_mk_map(k, v, l, r)) if _ht(l.l) >= _ht(l.r)

    return _rot_r(_mk_map(k, v, _rot_l(l), r))
  end
  if d < -1
    return _rot_l(_mk_map(k, v, l, r)) if _ht(r.r) >= _ht(r.l)

    return _rot_l(_mk_map(k, v, l, _rot_r(r)))
  end
  _mk_map(k, v, l, r)
end

def _map_ins(t, k, v)
  return AvlNode.new(k: k, v: v, l: nil, r: nil, h: 1) if t.nil?

  tk = t.k
  return _bal(tk, t.v, _map_ins(t.l, k, v), t.r) if k < tk
  return _bal(tk, t.v, t.l, _map_ins(t.r, k, v)) if k > tk

  _mk_map(k, v, t.l, t.r)
end

def _map_get(t, k)
  c = t
  until c.nil?
    ck = c.k
    if k < ck
      c = c.l
    elsif k > ck
      c = c.r
    else
      return c.v
    end
  end
  INF
end

def _mk_heap(d, u, a, b)
  ra = a.nil? ? 0 : a.rk
  rb = b.nil? ? 0 : b.rk
  if ra >= rb
    HeapNode.new(rk: rb + 1, d: d, u: u, l: a, r: b)
  else
    HeapNode.new(rk: ra + 1, d: d, u: u, l: b, r: a)
  end
end

def _heap_merge(h1, h2)
  return h2 if h1.nil?
  return h1 if h2.nil?

  if h1.d <= h2.d
    _mk_heap(h1.d, h1.u, h1.l, _heap_merge(h1.r, h2))
  else
    _mk_heap(h2.d, h2.u, h2.l, _heap_merge(h1, h2.r))
  end
end

def _heap_push(h, d, u)
  _heap_merge(HeapNode.new(rk: 1, d: d, u: u, l: nil, r: nil), h)
end

def makeAction(size)
  fixture_size = size > 0 ? size.to_i : 0
  total0 = fixture_size * fixture_size
  weights = Array.new(total0) { |i| 1 + ((i * 29 + 13) % 19) }.freeze

  ->(count) do
    sz = count < 0 ? 0 : (count > fixture_size ? fixture_size : count.to_i)
    return 0 if sz == 0

    total = sz * sz
    w0 = weights[0]
    dist = _map_ins(nil, 0, w0)
    heap = _heap_push(nil, w0, 0)

    until heap.nil?
      d = heap.d
      u = heap.u
      heap = _heap_merge(heap.l, heap.r)
      next if d > _map_get(dist, u)

      r = u / sz
      c = u - r * sz
      nbs = []
      nbs << (u - sz) if r > 0
      nbs << (u + sz) if r + 1 < sz
      nbs << (u - 1) if c > 0
      nbs << (u + 1) if c + 1 < sz

      dist, heap = nbs.reduce([dist, heap]) do |(dm, hp), v|
        nd = d + weights[v]
        if nd < _map_get(dm, v)
          [_map_ins(dm, v, nd), _heap_push(hp, nd, v)]
        else
          [dm, hp]
        end
      end
    end

    (0...total).reduce(0) { |acc, i| (acc * 7 + _map_get(dist, i)) % 1_000_003 }
  end
end
