# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(_size)
  ->(length) do
    acc = 0
    r = 0
    while r < 40
      total_sum = 0
      cnt = 0
      w_idx = 0
      w_acc = 0
      empty = true
      lo = 0
      hi = 0
      k = 0
      while k < length
        v = (k * 13 + acc + 7) % 1009
        if (v % 3) != 0 && (v % 7) != 0
          a = (v * 5 + 11) % 10007
          total_sum = (total_sum + a) % MOD
          cnt += 1
          w_acc = (w_acc + a * ((w_idx % 17) + 1)) % MOD
          w_idx += 1
          if empty
            empty = false
            lo = a
            hi = a
          else
            lo = a if a < lo
            hi = a if a > hi
          end
        end
        k += 1
      end
      res = (total_sum + cnt * 17 + w_acc * 3 + (hi - lo)) % MOD
      acc = (acc + res) % MOD
      r += 1
    end
    acc
  end
end
