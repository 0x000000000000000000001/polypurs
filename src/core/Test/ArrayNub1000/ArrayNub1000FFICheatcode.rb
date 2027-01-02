# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inp = Array.new(size) { |i| (i * 37 + 13) % 251 }

  lambda do |count|
    seen = {}
    out = []
    i = 0
    while i < count
      v = inp[i]
      unless seen[v]
        seen[v] = true
        out << v
      end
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
