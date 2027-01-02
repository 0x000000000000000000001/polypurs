# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) do
    a = 1
    b = 2
    i = 0
    while i < count
      return -1 if a < 0

      na = (a + b + i) % 1000003
      nb = (b * 3 + a + 1) % 1000003
      a = na
      b = nb
      i += 1
    end
    (a * 7 + b * 13) % 1000003
  end
end
