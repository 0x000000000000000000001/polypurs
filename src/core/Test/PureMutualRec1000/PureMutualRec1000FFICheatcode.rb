# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) do
    total = 0
    r = 10
    while r > 0
      acc = r
      state = 0
      n = count
      while n > 0
        if state == 0
          acc = (acc + n) % 1_000_003
          state = 1
        elsif state == 1
          acc = (acc + n * 2 + 1) % 1_000_003
          state = 2
        else
          acc = (acc + (n % 17) + 3) % 1_000_003
          state = 0
        end
        n -= 1
      end
      total += acc
      r -= 1
    end
    total
  end
end
