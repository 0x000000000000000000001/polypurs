# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inp = Array.new(size) { |i| size - i }

  lambda do |count|
    result = inp[0, count]
    result.sort!
    total = 0
    n = result.length
    i = 0
    while i < n
      total += (1 + (i & 1)) * result[i]
      i += 1
    end
    total
  end
end
