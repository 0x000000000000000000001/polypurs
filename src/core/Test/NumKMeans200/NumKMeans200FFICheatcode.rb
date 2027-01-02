# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(size)
  n0 = size > 0 ? _i32(size) : 0
  px = Array.new(n0, 0.0)
  py = Array.new(n0, 0.0)
  i = 0
  while i < n0
    cl = i % 8
    px[i] = (cl % 4) * 10.0 + (((i * 37 + 11) % 29) - 14) * 0.25
    py[i] = (cl >> 2) * 10.0 + (((i * 53 + 7) % 29) - 14) * 0.25
    i += 1
  end

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : _i32(count))
    cx = Array.new(8, 0.0)
    cy = Array.new(8, 0.0)
    c = 0
    while c < 8
      idx = c * 19
      if idx < lim
        cx[c] = px[idx]
        cy[c] = py[idx]
      end
      c += 1
    end

    sx = Array.new(8, 0.0)
    sy = Array.new(8, 0.0)
    cnt = Array.new(8, 0)

    it = 0
    while it < 15
      c = 0
      while c < 8
        sx[c] = 0.0
        sy[c] = 0.0
        cnt[c] = 0
        c += 1
      end
      j = 0
      while j < lim
        x = px[j]
        y = py[j]
        best = 0
        best_d = 1.0e18
        c = 0
        while c < 8
          dx = x - cx[c]
          dy = y - cy[c]
          d = dx * dx + dy * dy
          if d < best_d
            best_d = d
            best = c
          end
          c += 1
        end
        sx[best] += x
        sy[best] += y
        cnt[best] += 1
        j += 1
      end
      c = 0
      while c < 8
        if cnt[c] > 0
          inv = 1.0 / cnt[c]
          cx[c] = sx[c] * inv
          cy[c] = sy[c] * inv
        end
        c += 1
      end
      it += 1
    end

    s = 0.0
    c = 0
    while c < 8
      s = (s + cx[c] * (c + 1)) + cy[c] * 2.0
      c += 1
    end
    _i32(((s * 100.0).floor + 1000003) % 1000003)
  }
end
