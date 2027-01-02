# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  xs = Array.new(size, 0)
  i = 0
  while i < size
    xs[i] = ((i + 1) * 73 + 19) % 199
    i += 1
  end

  ->(count) {
    buf = xs[0, count]
    buf.sort!
    n = buf.length
    acc = 0
    idx = 0
    while idx < n
      v = buf[idx]
      j = idx + 1
      j += 1 while j < n && buf[j] == v
      acc = (acc * 31 + v * (j - idx)) % 1000003
      idx = j
    end
    acc
  }
end
