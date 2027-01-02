# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

def makeAction(size)
  xs = Array.new(size) { |i| (i * 41 + 7) % 5000 }

  lambda do |count|
    s1 = 0
    yes_idx = 0
    s2 = 0
    span_open = true
    rest_len = 0
    i = 0
    while i < count
      x = xs[i]
      if (x % 3) == 0
        s1 = (s1 + ((x + yes_idx * 2) % MOD)) % MOD
        yes_idx += 1
      elsif span_open && x < 4500
        s2 = (s2 + x) % MOD
      else
        span_open = false
        rest_len += 1
      end
      i += 1
    end
    (s1 + s2 + rest_len) % MOD
  end
end
