# frozen_string_literal: true

# FP-style native Ruby implementation (merge sort and persistent AVL union-find);
# preparation is outside the timed action.

Edge = Data.define(:u, :v, :w)
AvlNode = Data.define(:k, :v, :l, :r, :h)
KruskalState = Data.define(:parent, :rank, :taken, :total)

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

def _map_get_or(t, k, default_val)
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
  default_val
end

def _merge_sort(xs)
  n = xs.length
  return xs if n <= 1

  mid = n >> 1
  left = _merge_sort(xs[0, mid])
  right = _merge_sort(xs[mid, n - mid])
  out = []
  i = 0
  j = 0
  nl = left.length
  nr = right.length
  while i < nl && j < nr
    if left[i].w <= right[j].w
      out << left[i]
      i += 1
    else
      out << right[j]
      j += 1
    end
  end
  out.concat(left[i, nl - i]) if i < nl
  out.concat(right[j, nr - j]) if j < nr
  out.freeze
end

def _find_root(x, parent)
  p_val = _map_get_or(parent, x, x)
  return [x, parent] if p_val == x

  root, parent1 = _find_root(p_val, parent)
  parent2 = root == p_val ? parent1 : _map_ins(parent1, x, root)
  [root, parent2]
end

def makeAction(size)
  fixture_n = size > 0 ? size.to_i : 0
  edge_list = []
  u0 = 0
  while u0 < fixture_n
    edge_list << Edge.new(u: u0, v: (u0 + 1) % fixture_n, w: 1 + ((u0 * 17 + 3) % 997))
    edge_list << Edge.new(u: u0, v: (u0 * 7 + 13) % fixture_n, w: 1 + ((u0 * 31 + 11) % 997))
    edge_list << Edge.new(u: u0, v: (u0 * 13 + 29) % fixture_n, w: 1 + ((u0 * 47 + 5) % 997))
    u0 += 1
  end
  edges = edge_list.freeze

  ->(count) do
    n = count < 0 ? 0 : (count > fixture_n ? fixture_n : count.to_i)
    return 0 if n <= 1

    m = n * 3
    cur = m == edges.length ? edges : edges[0, m]
    sorted_edges = _merge_sort(cur)
    limit = n - 1

    st = sorted_edges.reduce(KruskalState.new(parent: nil, rank: nil, taken: 0, total: 0)) do |acc, e|
      if acc.taken >= limit || e.u >= n || e.v >= n
        acc
      else
        ru, p1 = _find_root(e.u, acc.parent)
        rv, p2 = _find_root(e.v, p1)
        if ru == rv
          KruskalState.new(parent: p2, rank: acc.rank, taken: acc.taken, total: acc.total)
        else
          rku = _map_get_or(acc.rank, ru, 0)
          rkv = _map_get_or(acc.rank, rv, 0)
          if rku < rkv
            p3 = _map_ins(p2, ru, rv)
            r3 = acc.rank
          elsif rku > rkv
            p3 = _map_ins(p2, rv, ru)
            r3 = acc.rank
          else
            p3 = _map_ins(p2, rv, ru)
            r3 = _map_ins(acc.rank, ru, rku + 1)
          end
          KruskalState.new(
            parent: p3,
            rank: r3,
            taken: acc.taken + 1,
            total: (acc.total + e.w) % 1_000_003
          )
        end
      end
    end
    (st.total * 13 + st.taken) % 1_000_003
  end
end
