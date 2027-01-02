# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

FpIntList = Data.define(:head, :tail)
FpSolList = Data.define(:head, :tail)

def _safe(queen, diag, qs)
  return true if qs.nil?

  q = qs.head
  queen != q && queen != q + diag && queen != q - diag && _safe(queen, diag + 1, qs.tail)
end

def _append_safe(k, soln, solns)
  return solns if k <= 0

  if _safe(k, 1, soln)
    _append_safe(k - 1, soln, FpSolList.new(FpIntList.new(k, soln), solns))
  else
    _append_safe(k - 1, soln, solns)
  end
end

def _extend(n, acc, solns)
  cur = solns
  res = acc
  until cur.nil?
    res = _append_safe(n, cur.head, res)
    cur = cur.tail
  end
  res
end

def _find_solutions(n, k)
  return FpSolList.new(nil, nil) if k == 0

  _extend(n, nil, _find_solutions(n, k - 1))
end

def _count_list(xs)
  acc = 0
  cur = xs
  until cur.nil?
    acc += 1
    cur = cur.tail
  end
  acc
end

def makeAction(_size)
  ->(count) { _count_list(_find_solutions(count, count)) }
end
