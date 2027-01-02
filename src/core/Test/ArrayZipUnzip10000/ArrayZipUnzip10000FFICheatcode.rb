# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  xs = Array.new(size) { |i| i + 1 }
  ys = Array.new(size) { |i| ((i + 1) % 500) + 1 }

  lambda do |count|
    zipped = Array.new(count)
    i = 0
    while i < count
      zipped[i] = [xs[i], ys[i]]
      i += 1
    end
    left = Array.new(count, 0)
    right = Array.new(count, 0)
    i = 0
    while i < count
      pair = zipped[i]
      left[i] = pair[0]
      right[i] = pair[1]
      i += 1
    end
    total = 0
    i = 0
    while i < count
      total += (1 + (i & 1)) * (left[i] + right[i])
      i += 1
    end
    total
  end
end
