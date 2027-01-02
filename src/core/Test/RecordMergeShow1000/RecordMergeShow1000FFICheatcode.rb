# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  la = 1
  lb = "hello"
  lc = "true"
  rd = 42
  re = "world"
  rf = 7
  ->(count) do
    acc = 0
    i = 0
    while i < count
      m = { a: la + i, b: lb, c: lc, d: rd, e: re, f: rf + i }
      s = "{ a: #{m[:a]}, b: \"#{m[:b]}\", c: #{m[:c]}, d: #{m[:d]}, e: \"#{m[:e]}\", f: #{m[:f]} }"
      acc += s.length
      i += 1
    end
    acc
  end
end
