# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL frequency map,
# leftist min-heap, and immutable Huffman tree); preparation is outside the timed action.

AvlNode = Data.define(:k, :v, :l, :r, :h)
HeapNode = Data.define(:rk, :val, :l, :r)
HuffNode = Data.define(:leaf, :w, :sym, :l, :r)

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

def _map_inc(t, k)
  return AvlNode.new(k: k, v: 1, l: nil, r: nil, h: 1) if t.nil?

  tk = t.k
  return _bal(tk, t.v, _map_inc(t.l, k), t.r) if k < tk
  return _bal(tk, t.v, t.l, _map_inc(t.r, k)) if k > tk

  _mk_map(k, t.v + 1, t.l, t.r)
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
  0
end

def _mk_heap(val, a, b)
  ra = a.nil? ? 0 : a.rk
  rb = b.nil? ? 0 : b.rk
  if ra >= rb
    HeapNode.new(rk: rb + 1, val: val, l: a, r: b)
  else
    HeapNode.new(rk: ra + 1, val: val, l: b, r: a)
  end
end

def _heap_merge(h1, h2)
  return h2 if h1.nil?
  return h1 if h2.nil?

  if h1.val.w <= h2.val.w
    _mk_heap(h1.val, h1.l, _heap_merge(h1.r, h2))
  else
    _mk_heap(h2.val, h2.l, _heap_merge(h1, h2.r))
  end
end

def _heap_push(h, val)
  _heap_merge(HeapNode.new(rk: 1, val: val, l: nil, r: nil), h)
end

def _build_tree(heap)
  return HuffNode.new(leaf: true, w: 0, sym: 0, l: nil, r: nil) if heap.nil?

  a = heap.val
  h1 = _heap_merge(heap.l, heap.r)
  return a if h1.nil?

  b = h1.val
  h2 = _heap_merge(h1.l, h1.r)
  combined = HuffNode.new(leaf: false, w: a.w + b.w, sym: 0, l: a, r: b)
  _build_tree(_heap_push(h2, combined))
end

def _weighted_depth_sum(depth, t)
  return (t.w * depth + t.sym) % 1_000_003 if t.leaf

  (_weighted_depth_sum(depth + 1, t.l) + _weighted_depth_sum(depth + 1, t.r)) % 1_000_003
end

def makeAction(size)
  n0 = size > 0 ? size.to_i : 0
  syms = Array.new(n0) { |i| (i * 37 + 11) % 256 }.freeze
  sym_range = (0...256).to_a.freeze

  ->(count) do
    total = syms.length
    k = count < 0 ? 0 : (count > total ? total : count.to_i)
    cur = k == total ? syms : syms[0, k]
    freqs = cur.reduce(nil) { |m, s| _map_inc(m, s) }
    init_heap = sym_range.reduce(nil) do |hp, sym|
      w = _map_get(freqs, sym)
      w > 0 ? _heap_push(hp, HuffNode.new(leaf: true, w: w, sym: sym, l: nil, r: nil)) : hp
    end
    tree = _build_tree(init_heap)
    bits = _weighted_depth_sum(0, tree)
    sym_range.reduce(bits) { |acc, sym| (acc * 3 + _map_get(freqs, sym)) % 1_000_003 }
  end
end
