# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _calc5(a)
  ->(b) { ->(c) { ->(d) { ->(e) { (a * 3 + b * 2 + c - d + e) % 1_000_003 } } } }
end

def makeAction(_size)
  ->(count) do
    (0...count).reduce(1) do |acc, i|
      _calc5(acc).call(i + 1).call(i % 17).call(i % 7).call((i % 13) + 1)
    end
  end
end
