# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL ordered maps); preparation is outside the timed action.

MOD = 1_000_003

Prod = Data.define(:prod_id, :cat, :unit_price, :cost)
Sale = Data.define(:prod_id, :region, :qty)
Group = Data.define(:revenue, :profit, :units)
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
    return _rot_r(_mk(k, v, l, r)) if _ht(l.l) >= _ht(l.r)

    return _rot_r(_mk(k, v, _rot_l(l), r))
  end
  if d < -1
    return _rot_l(_mk(k, v, l, r)) if _ht(r.r) >= _ht(r.l)

    return _rot_l(_mk(k, v, l, _rot_r(r)))
  end
  _mk(k, v, l, r)
end

def _ins(t, k, v)
  return _mk(k, v, nil, nil) if t.nil?

  cmp = k <=> t.k
  return _bal(t.k, t.v, _ins(t.l, k, v), t.r) if cmp < 0
  return _bal(t.k, t.v, t.l, _ins(t.r, k, v)) if cmp > 0

  _mk(k, v, t.l, t.r)
end

def _lookup(t, k)
  c = t
  until c.nil?
    cmp = k <=> c.k
    if cmp < 0
      c = c.l
    elsif cmp > 0
      c = c.r
    else
      return c.v
    end
  end
  nil
end

def _values_go(t, dst)
  return if t.nil?

  _values_go(t.l, dst)
  dst << t.v
  _values_go(t.r, dst)
end

def makeAction(size)
  prods = Array.new(100) do |i|
    cost = 20 + ((i * 19 + 5) % 180)
    Prod.new(i, i % 10, cost + 10 + ((i * 13) % 90), cost)
  end.freeze
  sales = Array.new(size) do |i|
    Sale.new((i * 37 + 11) % 120, (i * 7 + 3) % 8, 1 + ((i * 5) % 12))
  end.freeze

  lambda do |count|
    prod_map = prods.reduce(nil) { |m, p| _ins(m, p.prod_id, p) }
    seq = count == sales.length ? sales : sales[0, count]

    grouped = seq.reduce(nil) do |m, s|
      p = _lookup(prod_map, s.prod_id)
      next m if p.nil?

      key = [s.region, p.cat].freeze
      rev = s.qty * p.unit_price
      prof = s.qty * (p.unit_price - p.cost)
      g = _lookup(m, key)
      if g.nil?
        _ins(m, key, Group.new(rev, prof, s.qty))
      else
        _ins(m, key, Group.new(g.revenue + rev, g.profit + prof, g.units + s.qty))
      end
    end

    vals = []
    _values_go(grouped, vals)
    ordered = vals.each_with_index.sort_by { |g, idx| [-g.profit, idx] }.map(&:first)
    ordered.reduce(0) { |acc, g| (acc * 31 + g.revenue + g.profit * 3 + g.units) % MOD }
  end
end
