# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(_size)
  ->(count) do
    st = 17
    em = 0
    x = 0
    while x < count
      st = (st + x * 3 + 7) % MOD
      em = (em * 31 + st) % MOD if (x & 3) == 0
      x += 1
    end
    (st * 7 + em) % MOD
  end
end
