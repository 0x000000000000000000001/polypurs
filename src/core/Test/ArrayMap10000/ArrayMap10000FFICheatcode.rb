# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inp = Array.new(size) { |i| i + 1 }

  lambda do |count|
    result = Array.new(count, 0)
    i = 0
    while i < count
      result[i] = inp[i] + 1
      i += 1
    end
    total = 0
    j = 0
    while j < count
      total += (1 + (j & 1)) * result[j]
      j += 1
    end
    total
  end
end
