# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Expr = Data.define(:tag, :v, :l, :r)
ParseResult = Data.define(:ok, :i, :v)

def _eval_expr(e)
  return e.v if e.tag == 0
  return _eval_expr(e.l) + _eval_expr(e.r) if e.tag == 1
  return _eval_expr(e.l) - _eval_expr(e.r) if e.tag == 2

  _eval_expr(e.l) * _eval_expr(e.r)
end

def _parse_nat(s, i)
  j = i
  v = 0
  n = s.bytesize
  while j < n
    c = s.getbyte(j) - 48
    break if c < 0 || c > 9

    v = v * 10 + c
    j += 1
  end
  j > i ? ParseResult.new(true, j, v) : ParseResult.new(false, i, nil)
end

def _parse_atom(s, i)
  if i < s.bytesize && s.getbyte(i) == 40
    r = _parse_expr(s, i + 1)
    if r.ok && r.i < s.bytesize && s.getbyte(r.i) == 41
      return ParseResult.new(true, r.i + 1, r.v)
    end
    return ParseResult.new(false, i, nil)
  end
  n = _parse_nat(s, i)
  return ParseResult.new(true, n.i, Expr.new(0, n.v, nil, nil)) if n.ok && n.v.is_a?(Integer)

  ParseResult.new(false, i, nil)
end

def _parse_term(s, i)
  r = _parse_atom(s, i)
  return r unless r.ok

  n = s.bytesize
  while r.i < n && s.getbyte(r.i) == 42
    rhs = _parse_atom(s, r.i + 1)
    break unless rhs.ok

    r = ParseResult.new(true, rhs.i, Expr.new(3, 0, r.v, rhs.v))
  end
  r
end

def _parse_expr(s, i)
  r = _parse_term(s, i)
  return r unless r.ok

  n = s.bytesize
  while r.i < n
    ch = s.getbyte(r.i)
    break if ch != 43 && ch != 45

    rhs = _parse_term(s, r.i + 1)
    break unless rhs.ok

    r = ParseResult.new(true, rhs.i, Expr.new(ch == 43 ? 1 : 2, 0, r.v, rhs.v))
  end
  r
end

def _mk_expr_str(i)
  a = (i * 7 + 3) % 40 + 1
  b = (i * 11 + 5) % 30 + 1
  c = (i * 13 + 2) % 15 + 1
  d = (i * 5 + 1) % 12 + 1
  "(#{a}+#{b})*#{c}-(#{d}*#{c + 1}+#{a})+(#{b}+#{d})*3"
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  exprs = Array.new(n0) { |i| _mk_expr_str(i) }.freeze

  ->(count) {
    xs = count == exprs.length ? exprs : exprs.take(count > 0 ? count : 0)
    xs.reduce(0) do |acc, s|
      r = _parse_expr(s, 0)
      r.ok && r.v.is_a?(Expr) ? (acc + _eval_expr(r.v)) % 1000003 : acc - 1
    end
  }
end
