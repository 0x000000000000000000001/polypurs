# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  xs = Array.new(size) { |i| (i * 23 + 7) % 997 }

  ->(count) do
    ref = 0
    i = 0
    while i < count
      ref = (ref + i * 3) % MOD
      i += 1
    end
    i = 0
    while i < count
      ref = (ref + xs[i]) % MOD
      i += 1
    end
    e_res = 0
    i = 0
    while i < count
      v = xs[i]
      if v < 0
        e_res = -1
        break
      end
      e_res = (e_res + v * 5) % MOD
      i += 1
    end
    eff_res = 0
    r17 = ref % 17
    i = 0
    while i < count
      eff_res = (eff_res + xs[i] + r17) % MOD
      i += 1
    end
    (e_res + eff_res + ref) % MOD
  end
end
