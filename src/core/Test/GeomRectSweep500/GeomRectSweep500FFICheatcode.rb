# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size.to_i : 0
  total_events = n0 * 2
  ex = Array.new(total_events, 0)
  ey1 = Array.new(total_events, 0)
  ey2 = Array.new(total_events, 0)
  ed = Array.new(total_events, 0)
  k = 0
  idx0 = 0
  while idx0 < n0
    x1 = (idx0 * 37 + 11) % 420
    y1 = (idx0 * 53 + 7) % 420
    w = 10 + ((idx0 * 19 + 3) % 70)
    h = 10 + ((idx0 * 23 + 5) % 70)
    y2 = y1 + h

    ex[k] = x1
    ey1[k] = y1
    ey2[k] = y2
    ed[k] = 1
    k += 1

    ex[k] = x1 + w
    ey1[k] = y1
    ey2[k] = y2
    ed[k] = -1
    k += 1
    idx0 += 1
  end

  ->(count) do
    m = count <= 0 ? 0 : count.to_i * 2
    m = total_events if m > total_events
    if m <= 0x100000
      shift = 20
      mask = 0xFFFFF
    else
      shift = 32
      mask = 0xFFFFFFFF
    end
    order = Array.new(m)
    i = 0
    while i < m
      order[i] = (ex[i] << shift) | i
      i += 1
    end
    order.sort!

    cover = Array.new(500, 0)
    prev_x = 0
    active = 0
    area = 0
    i = 0
    while i < m
      idx = order[i] & mask
      x = ex[idx]
      area = (area + (x - prev_x) * active) % 1_000_003
      d = ed[idx]
      y = ey1[idx]
      y_end = ey2[idx]
      while y < y_end
        c = cover[y]
        c2 = c + d
        cover[y] = c2
        if c == 0 && c2 > 0
          active += 1
        elsif c > 0 && c2 == 0
          active -= 1
        end
        y += 1
      end
      prev_x = x
      i += 1
    end
    area
  end
end
