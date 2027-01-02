# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  xs = (1..size).to_a

  ->(count) do
    out1 = Array.new(count, 0)
    ok1 = true
    i = 0
    while i < count
      v = xs[i]
      if v > 2000
        ok1 = false
        break
      end
      out1[i] = v * 3 + 1
      i += 1
    end
    s1 = -1
    if ok1
      s1 = 0
      i = 0
      while i < count
        s1 = (s1 + out1[i]) % 1_000_003
        i += 1
      end
    end
    ok2 = true
    i = 0
    while i < count
      if xs[i] > 950
        ok2 = false
        break
      end
      i += 1
    end
    s1 + (ok2 ? count : 77)
  end
end
