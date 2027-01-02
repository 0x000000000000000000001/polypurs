# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(size)
  n0 = size > 0 ? _i32(size) : 0
  total = n0 * n0
  src = Array.new(total) { |i| (i * 53 + 17) % 256 }

  ->(count) {
    sz = count < 0 ? 0 : (count > n0 ? n0 : _i32(count))
    blur = Array.new(sz * sz, 0)
    lim = sz - 1
    y = 1
    while y < lim
      r0 = (y - 1) * sz
      r1 = y * sz
      r2 = (y + 1) * sz
      x = 1
      while x < lim
        blur[r1 + x] = (
          src[r0 + x - 1] +
          (src[r0 + x] << 1) +
          src[r0 + x + 1] +
          (src[r1 + x - 1] << 1) +
          (src[r1 + x] << 2) +
          (src[r1 + x + 1] << 1) +
          src[r2 + x - 1] +
          (src[r2 + x] << 1) +
          src[r2 + x + 1]
        ) >> 4
        x += 1
      end
      y += 1
    end

    acc = 0
    y = 1
    while y < lim
      r0 = (y - 1) * sz
      r1 = y * sz
      r2 = (y + 1) * sz
      x = 1
      while x < lim
        gx = (blur[r0 + x + 1] + (blur[r1 + x + 1] << 1) + blur[r2 + x + 1]) -
             (blur[r0 + x - 1] + (blur[r1 + x - 1] << 1) + blur[r2 + x - 1])
        gy = (blur[r2 + x - 1] + (blur[r2 + x] << 1) + blur[r2 + x + 1]) -
             (blur[r0 + x - 1] + (blur[r0 + x] << 1) + blur[r0 + x + 1])
        gx = -gx if gx < 0
        gy = -gy if gy < 0
        acc = (acc * 3 + gx + gy) % 1000003
        x += 1
      end
      y += 1
    end
    _i32(acc)
  }
end
