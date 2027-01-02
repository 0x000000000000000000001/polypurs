# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

# Tags: 0=Empty, 1=Eps, 2=Lit, 3=Alt, 4=Seq, 5=Star
Regex = Data.define(:tag, :ch, :a, :b)

EMPTY = Regex.new(0, "", nil, nil)
EPS   = Regex.new(1, "", nil, nil)

def _eq(x, y)
  return false if x.tag != y.tag
  return true if x.tag <= 1
  return x.ch == y.ch if x.tag == 2
  return _eq(x.a, y.a) if x.tag == 5

  _eq(x.a, y.a) && _eq(x.b, y.b)
end

def _nullable(r)
  t = r.tag
  return false if t == 0 || t == 2
  return true if t == 1 || t == 5
  return _nullable(r.a) || _nullable(r.b) if t == 3

  _nullable(r.a) && _nullable(r.b)
end

def _mk_alt(a, b)
  return b if a.tag == 0
  return a if b.tag == 0
  return a if _eq(a, b)

  Regex.new(3, "", a, b)
end

def _mk_seq(a, b)
  return EMPTY if a.tag == 0 || b.tag == 0
  return b if a.tag == 1
  return a if b.tag == 1

  Regex.new(4, "", a, b)
end

def _deriv(c, r)
  t = r.tag
  return EMPTY if t <= 1
  return r.ch == c ? EPS : EMPTY if t == 2
  return _mk_alt(_deriv(c, r.a), _deriv(c, r.b)) if t == 3

  if t == 4
    da = _mk_seq(_deriv(c, r.a), r.b)
    return _nullable(r.a) ? _mk_alt(da, _deriv(c, r.b)) : da
  end

  _mk_seq(_deriv(c, r.a), Regex.new(5, "", r.a, nil))
end

def _matches_go(r, s, i, n)
  return false if r.tag == 0
  return _nullable(r) if i >= n

  _matches_go(_deriv(s[i], r), s, i + 1, n)
end

def makeAction(size)
  lit_a = Regex.new(2, "a", nil, nil)
  lit_b = Regex.new(2, "b", nil, nil)
  ab = Regex.new(5, "", Regex.new(3, "", lit_a, lit_b), nil)
  pat = Regex.new(
    4,
    "",
    ab,
    Regex.new(
      4,
      "",
      lit_a,
      Regex.new(4, "", lit_b, Regex.new(4, "", lit_b, ab))
    )
  )
  bodies = %w[aababbaaba bbbaabaaab abababbbaa aaaaaaaaab bababababb].freeze
  samples = Array.new(size) do |i|
    body = bodies[i % 5]
    ((i % 2) == 0 ? "#{body}ab" : "ba#{body}").freeze
  end.freeze

  ->(count) do
    seq = count == size ? samples : samples[0, count]
    seq.reduce(0) do |acc, s|
      (acc * 3 + (_matches_go(pat, s, 0, s.length) ? 1 : 0)) % MOD
    end
  end
end
