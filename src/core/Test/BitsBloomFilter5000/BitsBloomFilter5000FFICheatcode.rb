# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) {
    words = Array.new(512, 0)
    i = 0
    while i < count
      k = i << 1
      ku = k & 0xFFFFFFFF
      p1 = ((k * 26543 + 17) ^ (ku >> 4)) & 16383
      p2 = ((k * 15973 + 97) ^ (ku >> 6)) & 16383
      p3 = ((k * 31337 + 53) ^ (ku >> 3)) & 16383
      words[p1 >> 5] |= 1 << (p1 & 31)
      words[p2 >> 5] |= 1 << (p2 & 31)
      words[p3 >> 5] |= 1 << (p3 & 31)
      i += 1
    end

    hits = 0
    limit = count << 1
    i = 0
    while i < limit
      iu = i & 0xFFFFFFFF
      p1 = ((i * 26543 + 17) ^ (iu >> 4)) & 16383
      if (words[p1 >> 5] & (1 << (p1 & 31))) != 0
        p2 = ((i * 15973 + 97) ^ (iu >> 6)) & 16383
        if (words[p2 >> 5] & (1 << (p2 & 31))) != 0
          p3 = ((i * 31337 + 53) ^ (iu >> 3)) & 16383
          hits += 1 if (words[p3 >> 5] & (1 << (p3 & 31))) != 0
        end
      end
      i += 1
    end
    ((hits + 0x80000000) & 0xFFFFFFFF) - 0x80000000
  }
end
