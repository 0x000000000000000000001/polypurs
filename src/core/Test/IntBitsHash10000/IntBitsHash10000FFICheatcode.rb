# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  xs = Array.new(size, 0)
  i = 0
  while i < size
    a = (((i.to_f * -1640531535.0).to_i + 0x80000000) & 0xFFFFFFFF) - 0x80000000
    b = ((i * 31 + 17 + 0x80000000) & 0xFFFFFFFF) - 0x80000000
    xs[i] = (((a ^ b) + 0x80000000) & 0xFFFFFFFF) - 0x80000000
    i += 1
  end

  ->(count) {
    h = -2128831035
    idx = 0
    while idx < count
      h1 = ((((h ^ xs[idx]).to_f * 16777619.0).to_i + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      h2 = ((((h1 << 13) | ((h1 & 0xFFFFFFFF) >> 19)) + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      t0 = (((h2.to_f * 5.0).to_i + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      t1 = ((t0 + 386429219 + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      h = (((t1 ^ ((h2 & 0xFFFFFFFF) >> 16)) + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      idx += 1
    end
    h & 2147483647
  }
end
