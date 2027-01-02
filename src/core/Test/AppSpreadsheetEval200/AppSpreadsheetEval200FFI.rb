# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL memo map); preparation is outside the timed action.

MOD = 1_000_003

Node = Data.define(:k, :v, :l, :r, :h)

Lit = Data.define(:val)
Ref = Data.define(:idx)
Add = Data.define(:a, :b)
Mul = Data.define(:a, :b)
SumRange = Data.define(:lo, :hi)
IfEven = Data.define(:cond, :then_br, :else_br)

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
  return _bal(t.k, t.v, _ins(t.l, k, v), t.r) if k < t.k
  return _bal(t.k, t.v, t.l, _ins(t.r, k, v)) if k > t.k

  _mk(k, v, t.l, t.r)
end

def _lookup(t, k)
  c = t
  until c.nil?
    if k < c.k
      c = c.l
    elsif k > c.k
      c = c.r
    else
      return c.v
    end
  end
  nil
end

def _eval_cell(sheet, idx, memo)
  cached = _lookup(memo, idx)
  return [cached, memo] unless cached.nil?
  return [0, memo] if idx < 0 || idx >= sheet.length

  v, memo1 = _eval_formula(sheet, sheet[idx], memo)
  [v, _ins(memo1, idx, v)]
end

def _eval_formula(sheet, f, memo)
  case f
  when Lit
    [f.val, memo]
  when Ref
    _eval_cell(sheet, f.idx, memo)
  when Add
    va, m1 = _eval_formula(sheet, f.a, memo)
    vb, m2 = _eval_formula(sheet, f.b, m1)
    [(va + vb) % MOD, m2]
  when Mul
    va, m1 = _eval_formula(sheet, f.a, memo)
    vb, m2 = _eval_formula(sheet, f.b, m1)
    [(va * vb) % MOD, m2]
  when SumRange
    (f.lo..f.hi).reduce([0, memo]) do |(acc, m), i|
      v, m1 = _eval_cell(sheet, i, m)
      [(acc + v) % MOD, m1]
    end
  else
    vc, m1 = _eval_formula(sheet, f.cond, memo)
    if vc.even?
      _eval_formula(sheet, f.then_br, m1)
    else
      _eval_formula(sheet, f.else_br, m1)
    end
  end
end

def _build_cell(i)
  return Lit.new(3 + ((i * 11 + 5) % 47)) if i < 20

  case i % 5
  when 0
    Add.new(Ref.new(i - 1), Mul.new(Ref.new(i - 7), Lit.new(3)))
  when 1
    SumRange.new(i > 8 ? i - 8 : 0, i - 1)
  when 2
    IfEven.new(
      Ref.new(i - 3),
      Add.new(Ref.new(i - 2), Lit.new(11)),
      Mul.new(Ref.new(i - 5), Lit.new(2))
    )
  when 3
    Mul.new(Ref.new((i * 3) % i), Add.new(Ref.new(i - 1), Lit.new(1)))
  else
    Add.new(SumRange.new(i > 5 ? i - 5 : 0, i - 1), Ref.new(i - 9))
  end
end

def makeAction(size)
  sheet = Array.new(size) { |i| _build_cell(i) }.freeze

  lambda do |count|
    seq = count == sheet.length ? sheet : sheet[0, count]
    acc, _memo = (0...seq.length).reduce([0, nil]) do |(a, m), i|
      v, m1 = _eval_cell(seq, i, m)
      [(a * 7 + v) % MOD, m1]
    end
    acc
  end
end
