# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _calc5(a, b, c, d, e)
  (a * 3 + b * 2 + c - d + e) % 1_000_003
end

def makeAction(_size)
  ->(count) do
    acc = 1
    i = 0
    while i < count
      acc = _calc5(acc, i + 1, i % 17, i % 7, (i % 13) + 1)
      i += 1
    end
    acc
  end
end
