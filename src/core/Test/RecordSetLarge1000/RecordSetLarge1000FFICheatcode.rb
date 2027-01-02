# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class RecordLarge
  attr_accessor :a, :b, :c, :d, :e, :f, :g, :h, :i, :j, :k, :l, :m, :n, :o, :p

  def initialize(a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p)
    @a = a
    @b = b
    @c = c
    @d = d
    @e = e
    @f = f
    @g = g
    @h = h
    @i = i
    @j = j
    @k = k
    @l = l
    @m = m
    @n = n
    @o = o
    @p = p
  end

  def copy
    dup
  end

  def total
    @a + @b + @c + @d + @e + @f + @g + @h +
      @i + @j + @k + @l + @m + @n + @o + @p
  end
end

def makeAction(_size)
  inp = RecordLarge.new(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16)
  ->(count) do
    result = inp.copy
    i = 0
    while i < count
      result.p += 1
      i += 1
    end
    result.total + inp.total
  end
end
