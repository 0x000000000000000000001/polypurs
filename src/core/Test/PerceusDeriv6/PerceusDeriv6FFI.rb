# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

FpExpr = Data.define(:tag, :val, :a, :b)

def _pown_go(a, k, acc)
  while k > 0
    acc = (acc * a) % 1000003
    k -= 1
  end
  acc
end

def _add_e(a, b)
  return FpExpr.new(0, (a.val + b.val) % 1000003, nil, nil) if a.tag == 0 && b.tag == 0
  return b if a.tag == 0 && a.val == 0
  return a if b.tag == 0 && b.val == 0
  return _add_e(b, a) if b.tag == 0
  if a.tag == 0 && b.tag == 2 && !b.a.nil? && b.a.tag == 0 && !b.b.nil?
    return _add_e(FpExpr.new(0, (a.val + b.a.val) % 1000003, nil, nil), b.b)
  end
  if b.tag == 2 && !b.a.nil? && b.a.tag == 0 && !b.b.nil?
    return _add_e(b.a, _add_e(a, b.b))
  end
  return _add_e(a.a, _add_e(a.b, b)) if a.tag == 2 && !a.a.nil? && !a.b.nil?

  FpExpr.new(2, 0, a, b)
end

def _mul_e(a, b)
  return FpExpr.new(0, (a.val * b.val) % 1000003, nil, nil) if a.tag == 0 && b.tag == 0
  return FpExpr.new(0, 0, nil, nil) if (a.tag == 0 && a.val == 0) || (b.tag == 0 && b.val == 0)
  return b if a.tag == 0 && a.val == 1
  return a if b.tag == 0 && b.val == 1
  return _mul_e(b, a) if b.tag == 0
  if a.tag == 0 && b.tag == 3 && !b.a.nil? && b.a.tag == 0 && !b.b.nil?
    return _mul_e(FpExpr.new(0, (a.val * b.a.val) % 1000003, nil, nil), b.b)
  end
  if b.tag == 3 && !b.a.nil? && b.a.tag == 0 && !b.b.nil?
    return _mul_e(b.a, _mul_e(a, b.b))
  end
  return _mul_e(a.a, _mul_e(a.b, b)) if a.tag == 3 && !a.a.nil? && !a.b.nil?

  FpExpr.new(3, 0, a, b)
end

def _pow_e(a, b)
  return FpExpr.new(0, _pown_go(a.val, b.val, 1), nil, nil) if a.tag == 0 && b.tag == 0
  return FpExpr.new(0, 1, nil, nil) if b.tag == 0 && b.val == 0
  return a if b.tag == 0 && b.val == 1
  return FpExpr.new(0, 0, nil, nil) if a.tag == 0 && a.val == 0

  FpExpr.new(4, 0, a, b)
end

def _ln_e(f)
  return FpExpr.new(0, 0, nil, nil) if f.tag == 0 && f.val == 1

  FpExpr.new(5, 0, f, nil)
end

def _deriv(x, e)
  t = e.tag
  return FpExpr.new(0, 0, nil, nil) if t == 0
  return FpExpr.new(0, x == e.val ? 1 : 0, nil, nil) if t == 1
  return _add_e(_deriv(x, e.a), _deriv(x, e.b)) if t == 2
  return _add_e(_mul_e(e.a, _deriv(x, e.b)), _mul_e(e.b, _deriv(x, e.a))) if t == 3
  if t == 4
    return _mul_e(
      _pow_e(e.a, e.b),
      _add_e(
        _mul_e(_mul_e(e.b, _deriv(x, e.a)), _pow_e(e.a, FpExpr.new(0, -1, nil, nil))),
        _mul_e(_ln_e(e.a), _deriv(x, e.b))
      )
    )
  end

  _mul_e(_deriv(x, e.a), _pow_e(e.a, FpExpr.new(0, -1, nil, nil)))
end

def _count_nodes(e)
  return 1 if e.tag <= 1
  return 1 + _count_nodes(e.a) if e.tag == 5

  1 + _count_nodes(e.a) + _count_nodes(e.b)
end

def _nest(i, e, acc)
  return acc if i <= 0

  e_next = _deriv(1, e)
  c = _count_nodes(e_next)
  _nest(i - 1, e_next, (acc * 31 + c) % 1000003)
end

def makeAction(_size)
  ->(count) {
    init = FpExpr.new(4, 0, FpExpr.new(1, 1, nil, nil), FpExpr.new(1, 1, nil, nil))
    _nest(count, init, 0)
  }
end
