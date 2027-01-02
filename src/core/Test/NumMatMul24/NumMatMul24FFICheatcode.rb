# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(size)
  n0 = size > 0 ? _i32(size) : 0
  total = n0 * n0
  a = Array.new(total) { |i| ((i * 13 + 5) % 23) * 0.25 }
  b = Array.new(total) { |i| ((i * 19 + 7) % 29) * 0.25 }

  ->(count) {
    n = count < 0 ? 0 : (count > n0 ? n0 : _i32(count))
    c_row = Array.new(n, 0.0)
    s = 0.0
    i = 0
    while i < n
      j = 0
      while j < n
        c_row[j] = 0.0
        j += 1
      end
      row_i = i * n
      k = 0
      while k < n
        aik = a[row_i + k]
        row_k = k * n
        j = 0
        while j < n
          c_row[j] += aik * b[row_k + j]
          j += 1
        end
        k += 1
      end
      j = 0
      while j < n
        s += c_row[j]
        j += 1
      end
      i += 1
    end
    _i32((s * 10.0).floor % 1000003)
  }
end
