# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inp = Array.new(size) { |i| i + 1 }

  lambda do |count|
    out = []
    i = 0
    while i < count
      x = inp[i]
      out << (x * 2 + 1) if (x % 3) != 0
      i += 1
    end
    total = 0
    n = out.length
    j = 0
    while j < n
      total += (1 + (j & 1)) * out[j]
      j += 1
    end
    total
  end
end
