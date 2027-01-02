# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

STEP_WEIGHTS = [0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875, 1.0].freeze
TAG_OFFSETS = [3, 7, 11, 13, 17, 19, 23, 29].freeze
INDICES = (0...24).to_a.freeze

Cell = Data.define(:active, :energy, :tag)
Particle = Data.define(:w, :x, :y, :z)

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _wrap16(v)
  v -= 32.0 while v >= 16.0
  v += 32.0 while v < -16.0
  v
end

def _init_cells(seed)
  INDICES.map do |i|
    Cell.new(
      ((i + seed) & 1) == 0,
      _wrap16(STEP_WEIGHTS[(i * 5 + seed) & 7] + (((i + seed) & 2) == 0 ? 1.0 : -0.5)),
      (i * 13 + seed * 7) & 255
    )
  end.freeze
end

def _init_particles(seed)
  INDICES.map do |i|
    w0 = STEP_WEIGHTS[(i + seed) & 7]
    w1 = STEP_WEIGHTS[(i * 3 + seed) & 7]
    Particle.new(
      _wrap16(w0 + 0.5),
      _wrap16(w1 - 0.75),
      _wrap16(w0 - w1),
      _wrap16(w0 + w1 - 0.25)
    )
  end.freeze
end

def _step_cells(rnd, cells)
  INDICES.map do |i|
    c = cells[i]
    prev_c = cells[(i + 23) % 24]
    next_c = cells[(i + 1) % 24]
    w = STEP_WEIGHTS[(i + rnd) & 7]
    off = TAG_OFFSETS[(i * 3 + rnd) & 7]
    delta = c.active ? (w + prev_c.energy - next_c.energy) : (next_c.energy - prev_c.energy - w)
    e_next = _wrap16(c.energy + delta)
    t_next = (c.tag ^ (prev_c.tag + next_c.tag + off)) & 1023
    act_next = (t_next & 1) == 0 || (c.active != next_c.active)
    Cell.new(act_next, e_next, t_next)
  end.freeze
end

def _step_particles(rnd, cells, parts)
  INDICES.map do |i|
    pt = parts[i]
    c = cells[i]
    nbr = parts[(i + 5) % 24]
    bias = c.active ? 0.25 : -0.125
    s = STEP_WEIGHTS[(c.tag + rnd) & 7]
    Particle.new(
      _wrap16(pt.w + c.energy - nbr.z + bias),
      _wrap16(pt.x + nbr.w - pt.y + s),
      _wrap16(pt.y + nbr.x - pt.z - bias),
      _wrap16(pt.z + nbr.y - pt.w + c.energy)
    )
  end.freeze
end

def _run_round(state, rnd)
  cells, parts = state
  c1 = _step_cells(rnd, cells)
  pivot = (rnd * 7) % 24
  pc = c1[pivot]
  new_pc = Cell.new(!pc.active, _wrap16(pc.energy + 0.375), _i32(pc.tag ^ _i32(rnd * 17)))
  c2 = (c1[0, pivot] + [new_pc] + c1[(pivot + 1)..]).freeze
  p1 = _step_particles(rnd, c2, parts)
  part = p1[pivot]
  new_part = Particle.new(
    _wrap16(part.w + 0.5),
    _wrap16(part.x - 0.25),
    _wrap16(part.y + 0.125),
    _wrap16(part.z - 0.375)
  )
  p2 = (p1[0, pivot] + [new_part] + p1[(pivot + 1)..]).freeze
  [c2, p2]
end

def _checksum(cells, parts)
  c_hash = cells.reduce(0) do |acc, c|
    e8 = (c.energy * 8.0).floor
    b = c.active ? 1 : 0
    lhs = _i32(_i32(_i32(_i32(acc * 31) + _i32(c.tag * 17)) + _i32(e8 * 7)) + b)
    rhs = _i32(_i32(c.tag * 131) + e8)
    _i32(lhs ^ rhs)
  end
  parts.reduce(c_hash) do |acc, pt|
    q = _i32(
      _i32(
        _i32(_i32((pt.w * 8.0).floor * 3) + _i32((pt.x * 8.0).floor * 5)) +
          _i32((pt.y * 8.0).floor * 7)
      ) + _i32((pt.z * 8.0).floor * 11)
    )
    lhs = _i32(_i32(acc * 37) + q)
    rhs = _i32(_i32(q * 19) + 1)
    _i32(lhs ^ rhs)
  end
end

def makeAction(seed)
  seed_val = _i32(seed)

  lambda do |rounds|
    cells0 = _init_cells(seed_val)
    parts0 = _init_particles(seed_val)
    cells, parts = (0...rounds).reduce([cells0, parts0]) { |state, rnd| _run_round(state, rnd) }
    _checksum(cells, parts)
  end
end
