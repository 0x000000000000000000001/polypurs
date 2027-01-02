# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

def makeAction(size)
  xs = Array.new(size) { |i| (i * 79 + 17) % 5000 }

  lambda do |count|
    st = xs[0, count]
    i = 0
    while i < 50
      idx = i * 50
      st[idx, 2] = [idx + 1, idx + 2, idx + 3]
      i += 1
    end
    n = st.length
    s = n >= 5 ? n - 5 : 0
    st[s, 2] = [999, 998]
    st << 777
    i = 0
    while i < 500
      st[i * 7] = (i * 53 + 11) % 1000
      i += 1
    end
    st << 42
    st.sort!
    acc = 0
    len = st.length
    j = 0
    while j < len
      acc = (acc * 3 + st[j]) % MOD
      j += 1
    end
    acc
  end
end
