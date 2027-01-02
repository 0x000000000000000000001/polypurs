# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

Lit = Data.define(:v)
Var = Data.define(:v)
Neg = Data.define(:a)
Add = Data.define(:a, :b)
Mul = Data.define(:a, :b)
IfExpr = Data.define(:a, :b, :c)

def _build(n, seed)
  return (seed % 3) == 0 ? Var.new(seed % 31) : Lit.new(seed % 7) if n <= 1
  return Neg.new(_build(1, (seed + 1) % 100003)) if n == 2

  r = seed % 4
  if r == 0
    l = (n - 1) >> 1
    Add.new(_build(l, (seed * 3 + 1) % 100003), _build(n - 1 - l, (seed * 5 + 2) % 100003))
  elsif r == 1
    l = (n - 1) >> 1
    Mul.new(_build(l, (seed * 7 + 3) % 100003), _build(n - 1 - l, (seed * 11 + 4) % 100003))
  elsif r == 2
    Neg.new(_build(n - 1, (seed + 13) % 100003))
  else
    a = (n - 1) / 3
    b = (n - 1 - a) >> 1
    IfExpr.new(
      _build(a, (seed + 1) % 100003),
      _build(b, (seed + 2) % 100003),
      _build(n - 1 - a - b, (seed + 3) % 100003)
    )
  end
end

def _rewrite(e)
  case e
  when Lit
    Lit.new(e.v)
  when Var
    Var.new(e.v + 1)
  when Neg
    r = _rewrite(e.a)
    return r.a if r.is_a?(Neg)
    return Lit.new((10007 - r.v) % 10007) if r.is_a?(Lit)

    Neg.new(r)
  when Add
    l = _rewrite(e.a)
    r = _rewrite(e.b)
    return Lit.new((l.v + r.v) % 10007) if l.is_a?(Lit) && r.is_a?(Lit)
    return l if r.is_a?(Lit) && r.v == 0
    return r if l.is_a?(Lit) && l.v == 0

    Add.new(l, r)
  when Mul
    l = _rewrite(e.a)
    r = _rewrite(e.b)
    return Lit.new((l.v * r.v) % 10007) if l.is_a?(Lit) && r.is_a?(Lit)
    return Lit.new(0) if (r.is_a?(Lit) && r.v == 0) || (l.is_a?(Lit) && l.v == 0)
    return l if r.is_a?(Lit) && r.v == 1
    return r if l.is_a?(Lit) && l.v == 1

    Mul.new(l, r)
  else
    c = _rewrite(e.a)
    return c.v == 0 ? _rewrite(e.c) : _rewrite(e.b) if c.is_a?(Lit)

    IfExpr.new(c, _rewrite(e.b), _rewrite(e.c))
  end
end

def _hash_ast(e)
  case e
  when Lit
    (e.v * 3 + 1) % MOD
  when Var
    (e.v * 5 + 2) % MOD
  when Neg
    (_hash_ast(e.a) * 7 + 3) % MOD
  when Add
    (_hash_ast(e.a) * 11 + _hash_ast(e.b) * 13 + 5) % MOD
  when Mul
    (_hash_ast(e.a) * 17 + _hash_ast(e.b) * 19 + 7) % MOD
  else
    (_hash_ast(e.a) * 23 + _hash_ast(e.b) * 29 + _hash_ast(e.c) * 31 + 11) % MOD
  end
end

def makeAction(size)
  ast = _build(size, 17)

  lambda do |_count|
    _hash_ast(_rewrite(ast))
  end
end
