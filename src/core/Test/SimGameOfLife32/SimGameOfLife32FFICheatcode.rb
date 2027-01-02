# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(_size)
  init_grid = Array.new(1024) { |i| ((i * 17 + 3) % 5) < 2 ? 1 : 0 }

  ->(gens) do
    max_g = gens > 0 ? _i32(gens) : 0
    cur = init_grid.dup
    nxt = Array.new(1024, 0)
    g = 0
    while g < max_g
      y = 0
      while y < 32
        ym = ((y - 1) & 31) << 5
        y0 = y << 5
        yp = ((y + 1) & 31) << 5
        x = 0
        while x < 32
          xm = (x - 1) & 31
          xp = (x + 1) & 31
          nb = cur[ym + xm] + cur[ym + x] + cur[ym + xp] +
               cur[y0 + xm] + cur[y0 + xp] +
               cur[yp + xm] + cur[yp + x] + cur[yp + xp]
          idx = y0 + x
          nxt[idx] = (nb == 3 || (cur[idx] == 1 && nb == 2)) ? 1 : 0
          x += 1
        end
        y += 1
      end
      cur, nxt = nxt, cur
      g += 1
    end
    acc = 0
    i = 0
    while i < 1024
      acc = (acc + cur[i] * (i + 1)) % 1000003
      i += 1
    end
    _i32(acc)
  end
end
