# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) {
    total = 0
    r = 10
    while r > 0
      x = r
      k = count
      while k > 0
        x = (x + k) % 1000003
        x = (x * 2 + 1) % 1000003
        x = (x + k) % 1000003
        k -= 1
      end
      total += x
      r -= 1
    end
    total
  }
end
