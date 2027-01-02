# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _next_cell(cur, idx)
  y = idx >> 5
  x = idx & 31
  row_up = ((y - 1) & 31) << 5
  row_mid = y << 5
  row_dn = ((y + 1) & 31) << 5
  xm = (x - 1) & 31
  xp = (x + 1) & 31
  nb = cur[row_up + xm] + cur[row_up + x] + cur[row_up + xp] +
       cur[row_mid + xm] + cur[row_mid + xp] +
       cur[row_dn + xm] + cur[row_dn + x] + cur[row_dn + xp]
  (nb == 3 || (cur[idx] == 1 && nb == 2)) ? 1 : 0
end

def _step_grid(cur, indices)
  indices.map { |idx| _next_cell(cur, idx) }.freeze
end

def _sum_grid(cur, indices)
  indices.reduce(0) { |acc, i| (acc + cur[i] * (i + 1)) % 1000003 }
end

def _gen_loop(g, max_g, cur, indices)
  return _sum_grid(cur, indices) if g >= max_g

  _gen_loop(g + 1, max_g, _step_grid(cur, indices), indices)
end

def makeAction(_size)
  indices = (0...1024).to_a.freeze
  init_grid = indices.map { |i| ((i * 17 + 3) % 5) < 2 ? 1 : 0 }.freeze

  ->(gens) do
    max_g = gens > 0 ? _i32(gens) : 0
    _i32(_gen_loop(0, max_g, init_grid, indices))
  end
end
