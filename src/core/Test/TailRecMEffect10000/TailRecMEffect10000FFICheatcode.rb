# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) do
    v = 1
    i = 0
    while i < count
      v = (v * 3 + i + 7) % 1000003
      i += 1
    end
    v
  end
end
