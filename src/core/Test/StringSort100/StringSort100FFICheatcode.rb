# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  words = Array.new(size) { |i| "word_#{(i * 73 + 19) % 97}_#{i}".freeze }.freeze

  ->(count) do
    xs = words[0, count]
    xs.sort!
    acc = 0
    idx = 0
    n = xs.length
    while idx < n
      s = xs[idx]
      acc += (1 + (idx % 3)) * (s.bytesize * 17 + s.getbyte(5))
      idx += 1
    end
    acc
  end
end
