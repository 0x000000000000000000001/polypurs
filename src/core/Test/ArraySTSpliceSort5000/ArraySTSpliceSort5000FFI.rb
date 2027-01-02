# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

def _splice(arr, start, delete_count, items)
  n = arr.length
  idx = if start < 0
          pos = n + start
          pos < 0 ? 0 : pos
        elsif start > n
          n
        else
          start
        end
  dc = delete_count < 0 ? 0 : delete_count
  arr[idx, dc] = items
end

def makeAction(size)
  xs = Array.new(size) { |i| (i * 79 + 17) % 5000 }.freeze

  lambda do |count|
    st = xs[0, count]
    50.times do |i|
      idx = i * 50
      _splice(st, idx, 2, [idx + 1, idx + 2, idx + 3])
    end
    _splice(st, -5, 2, [999, 998])
    _splice(st, 999999, 5, [777])
    500.times { |i| st[i * 7] = (i * 53 + 11) % 1000 }
    st << 42
    ordered = st.sort
    ordered.reduce(0) { |acc, x| (acc * 3 + x) % MOD }
  end
end
