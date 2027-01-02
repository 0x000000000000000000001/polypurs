# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size : 0
  as_vals = Array.new(n0) { |i| (i * 37 + 11) % 1500 }
  bs_vals = Array.new(n0) { |i| 500 + ((i * 43 + 7) % 1500) }
  qs_vals = Array.new(n0) { |i| (i * 29) % 2200 }

  ->(count) do
    sa = Array.new(2200, false)
    sb = Array.new(2200, false)
    i = 0
    while i < count
      sa[as_vals[i]] = true
      sb[bs_vals[i]] = true
      i += 1
    end
    su_size = 0
    s1 = 0
    s2 = 0
    x = 0
    while x < 2200
      in_a = sa[x]
      in_b = sb[x]
      su_size += 1 if in_a || in_b
      if in_a
        if in_b
          s1 = (s1 + x) % 1000003
        else
          s2 = (s2 + x) % 1000003
        end
      end
      x += 1
    end
    hits = 0
    i = 0
    while i < count
      q = qs_vals[i]
      hits += 1 if sa[q] || sb[q]
      i += 1
    end
    (hits * 13 + s1 + s2 + su_size) % 1000003
  end
end
