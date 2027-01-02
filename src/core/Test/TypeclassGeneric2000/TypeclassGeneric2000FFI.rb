# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

GVal = Data.define(:tag, :a, :b, :s, :c)

def _mk_val(i)
  m = i % 6
  if m == 0
    GVal.new(0, 0, false, "", 0)
  elsif m == 1
    GVal.new(1, 0, (i % 2) == 0, "", 0)
  elsif m == 2
    GVal.new(2, i * 7, false, "", 0)
  elsif m == 3
    GVal.new(3, 0, false, "str_#{i % 31}", 0)
  elsif m == 4
    GVal.new(4, i, false, "p_#{i % 19}", 0)
  else
    GVal.new(5, i, false, "n_#{i % 23}", i * 3)
  end
end

def _cmp_val(x, y)
  return x.tag <=> y.tag if x.tag != y.tag

  t = x.tag
  if t == 0
    0
  elsif t == 1
    x.b == y.b ? 0 : (x.b ? 1 : -1)
  elsif t == 2
    x.a <=> y.a
  elsif t == 3
    x.s <=> y.s
  elsif t == 4
    return x.a <=> y.a if x.a != y.a

    x.s <=> y.s
  else
    return x.a <=> y.a if x.a != y.a
    return x.s <=> y.s if x.s != y.s

    x.c <=> y.c
  end
end

def _show_val(x)
  t = x.tag
  if t == 0
    "GNull"
  elsif t == 1
    "(GBool #{x.b ? "true" : "false"})"
  elsif t == 2
    "(GInt #{x.a})"
  elsif t == 3
    "(GStr \"#{x.s}\")"
  elsif t == 4
    "(GPair #{x.a} \"#{x.s}\")"
  else
    "(GNode #{x.a} \"#{x.s}\" #{x.c})"
  end
end

def makeAction(size)
  xs = Array.new(size) { |i| _mk_val(i) }.freeze

  lambda do |count|
    return 0 unless count > 1

    (0...(count - 1)).reduce(0) do |acc, i|
      a = xs[i]
      b = xs[i + 1]
      c = _cmp_val(a, b)
      eq_bit = c == 0 ? 1 : 0
      cmp_bit = c < 0 ? 2 : (c == 0 ? 3 : 5)
      show_len = (i % 4) == 0 ? _show_val(a).length : 0
      (acc + eq_bit + cmp_bit + show_len) % 1000003
    end
  end
end
