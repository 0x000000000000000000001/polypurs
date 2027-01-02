# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  chunks = Array.new(size) { |i| Array.new(100) { |j| i * 100 + j + 1 } }

  lambda do |count|
    flat = []
    i = 0
    while i < count
      flat.concat(chunks[i])
      i += 1
    end
    total = 0
    n = flat.length
    j = 0
    while j < n
      total += (1 + (j & 1)) * flat[j]
      j += 1
    end
    total
  end
end
