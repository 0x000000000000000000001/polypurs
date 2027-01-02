# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _solve(n, row, placed)
  return 1 if row == n

  count = 0
  q = 1
  while q <= n
    ok = true
    i = 0
    while i < row
      d = row - i
      p = placed[i]
      if p == q || p == q + d || p == q - d
        ok = false
        break
      end
      i += 1
    end
    if ok
      placed[row] = q
      count += _solve(n, row + 1, placed)
    end
    q += 1
  end
  count
end

def makeAction(_size)
  ->(count) {
    placed = Array.new(count > 0 ? count : 1, 0)
    _solve(count, 0, placed)
  }
end
