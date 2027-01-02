# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  deltas = Array.new(size)
  i = 0
  while i < size
    k1 = "sym_#{(i * 11 + 3) % 503}"
    v1 = (i % 17) + 1
    k2 = "sym_#{(i * 7 + 1) % 503}"
    v2 = (i % 13) + 1
    deltas[i] = k1 == k2 ? [[k2, v2]] : [[k1, v1], [k2, v2]]
    i += 1
  end

  ->(count) {
    merged = {}
    idx = 0
    while idx < count
      d = deltas[idx]
      j = 0
      dn = d.length
      while j < dn
        pair = d[j]
        k = pair[0]
        merged[k] = (merged[k] || 0) + pair[1]
        j += 1
      end
      idx += 1
    end
    total = 0
    merged.each_value { |v| total = (total + v) % 1000000007 }
    total + merged.length
  }
end
