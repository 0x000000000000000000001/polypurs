# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

Ref = Struct.new(:value)

def makeAction(_size)
  ->(count) do
    ref = Ref.new(0)
    i = 0
    while i < count
      ref.value += 1
      i += 1
    end
    ref.value
  end
end
