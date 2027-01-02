# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class RecordMedium
  attr_accessor :a, :b, :c, :d, :e, :f, :g, :h

  def initialize(a, b, c, d, e, f, g, h)
    @a = a
    @b = b
    @c = c
    @d = d
    @e = e
    @f = f
    @g = g
    @h = h
  end

  def copy
    dup
  end

  def total
    @a + @b + @c + @d + @e + @f + @g + @h
  end
end

def makeAction(_size)
  inp = RecordMedium.new(1, 2, 3, 4, 5, 6, 7, 8)
  ->(count) do
    result = inp.copy
    i = 0
    while i < count
      result.h += 1
      i += 1
    end
    result.total + inp.total
  end
end
