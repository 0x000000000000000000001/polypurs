# frozen_string_literal: true

# FP-style native Ruby implementation.

ZERO_C = ->(_f) { ->(x) { x } }

def _succ_c(n)
  ->(f) { ->(x) { f.call(n.call(f).call(x)) } }
end

def _mul_c(m)
  ->(n) { ->(f) { ->(x) { m.call(n.call(f)).call(x) } } }
end

def _from_int(n)
  return ZERO_C if n == 0

  _succ_c(_from_int(n - 1))
end

def _to_int(n)
  n.call(->(x) { x + 1 }).call(0)
end

def _c10(n)
  _from_int(n)
end

def _c100(n)
  _mul_c(_c10(n)).call(_c10(n))
end

def _c10k(n)
  _mul_c(_c100(n)).call(_c100(n))
end

def _c100k(n)
  _mul_c(_c10k(n)).call(_c10(n))
end

def runChurchFFI(limit)
  _to_int(_c100k(limit))
end
