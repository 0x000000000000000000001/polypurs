# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _edit_dist(x, y, m, buf0, buf1)
  p0 = buf0
  p1 = buf1
  j = 0
  while j <= m
    p0[j] = j
    j += 1
  end
  i = 1
  while i <= m
    p1[0] = i
    ca = x[i - 1]
    left = i
    j = 1
    while j <= m
      diag = p0[j - 1]
      cost = if ca == y[j - 1]
               diag
             else
               up = p0[j]
               mn = diag < up ? diag : up
               mn = left if left < mn
               mn + 1
             end
      p1[j] = cost
      left = cost
      j += 1
    end
    tmp = p0
    p0 = p1
    p1 = tmp
    i += 1
  end
  p0[m]
end

def makeAction(size)
  length = size > 0 ? size : 0
  a = Array.new(length) { |i| 97 + ((i * 5 + 7) % 13) }.freeze
  b = Array.new(length) { |i| 97 + ((i * 9 + 7) % 13) }.freeze
  c = Array.new(length) { |i| 97 + ((i * 11 + 7) % 13) }.freeze

  ->(count) {
    k = count < 0 ? 0 : (count > length ? length : count)
    prev = Array.new(k + 1, 0)
    curr = Array.new(k + 1, 0)
    d1 = _edit_dist(a, b, k, prev, curr)
    d2 = _edit_dist(b, c, k, prev, curr)
    d3 = _edit_dist(a, c, k, prev, curr)
    d1 * 10_000 + d2 * 100 + d3
  }
end
