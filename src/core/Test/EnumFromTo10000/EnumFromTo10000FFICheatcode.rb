# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) do
    arr = Array.new(count, 0)
    i = 0
    while i < count
      arr[i] = i + 1
      i += 1
    end
    total = 0
    i = 0
    while i < count
      total += (1 + (i & 1)) * arr[i]
      i += 1
    end
    total
  end
end
