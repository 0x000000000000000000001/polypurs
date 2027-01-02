# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  data = Array.new(size) { |i| i + 1 }

  ->(count) do
    out = Array.new(count, 0)
    i = 0
    while i < count
      x = data[i]
      return -1 if x <= 0

      out[i] = x + (i % 7)
      i += 1
    end
    total = 0
    i = 0
    while i < count
      total += (1 + (i & 1)) * out[i]
      i += 1
    end
    total
  end
end
