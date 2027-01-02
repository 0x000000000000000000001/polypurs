# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

CALC5 = ->(a, b, c, d, e) { (a * 3 + b * 2 + c - d + e) % 1_000_003 }

def _apply5(f, a, b, c, d, e)
  f.call(a, b, c, d, e)
end

def makeAction(_size)
  ->(count) do
    (0...count).reduce(1) do |acc, i|
      _apply5(CALC5, acc, i + 1, i % 17, i % 7, (i % 13) + 1)
    end
  end
end
