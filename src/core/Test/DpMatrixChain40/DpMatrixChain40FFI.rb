# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL DP table); preparation is outside the timed action.

MOD = 1_000_003

Node = Data.define(:k, :v, :l, :r, :h)

def _ht(t)
  t.nil? ? 0 : t.h
end

def _mk(k, v, l, r)
  hl = _ht(l)
  hr = _ht(r)
  Node.new(k, v, l, r, 1 + (hl > hr ? hl : hr))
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
  return _mk(k, v, nil, nil) if t.nil?
  return _bal(t.k, t.v, _ins(t.l, k, v), t.r) if k < t.k
  return _bal(t.k, t.v, t.l, _ins(t.r, k, v)) if k > t.k

  _mk(k, v, t.l, t.r)
end

def _lookup(t, k)
  c = t
  while !c.nil?
    if k < c.k
      c = c.l
    elsif k > c.k
      c = c.r
    else
      return c.v
    end
  end
  0
end

def makeAction(size)
  max_n = size > 0 ? size : 0
  dims = Array.new(max_n + 1) { |i| 5 + ((i * 17 + 11) % 43) }.freeze

  ->(count) {
    n = count < 0 ? 0 : (count > max_n ? max_n : count)
    return 0 if n <= 1

    dp = (2..n).reduce(nil) do |dp_len, chain_len|
      (0..(n - chain_len)).reduce(dp_len) do |dp_i, i|
        j = i + chain_len - 1
        di = dims[i]
        dj1 = dims[j + 1]
        best = (i...j).reduce(1_000_000_000) do |acc, k|
          left_cost = i == k ? 0 : _lookup(dp_i, i * n + k)
          right_cost = k + 1 == j ? 0 : _lookup(dp_i, (k + 1) * n + j)
          cost = left_cost + right_cost + di * dims[k + 1] * dj1
          cost < acc ? cost : acc
        end
        _ins(dp_i, i * n + j, best)
      end
    end
    _lookup(dp, n - 1) % MOD
  }
end
