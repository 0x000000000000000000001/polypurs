# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class RecordSmall
  attr_accessor :a, :b

  def initialize(a, b)
    @a = a
    @b = b
  end

  def copy
    dup
  end

  def total
    @a + @b
  end
end

def makeAction(_size)
  inp = RecordSmall.new(1, 2)
  ->(count) do
    result = inp.copy
    i = 0
    while i < count
      result.b += 1
      i += 1
    end
    result.total + inp.total
  end
end
