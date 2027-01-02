# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

Ref = Struct.new(:value)

def makeAction(_size)
  ->(count) do
    ref = Ref.new(0)
    i = 1
    while i <= count
      ref.value = i
      i += 1
    end
    ref.value
  end
end
