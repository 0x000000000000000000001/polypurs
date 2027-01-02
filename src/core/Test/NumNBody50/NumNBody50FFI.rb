# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Body = Data.define(:x, :y, :z, :vx, :vy, :vz, :mass)
DEFAULT_BODY = Body.new(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0)

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _run_st
  yield
end

def _peek_body(i, arr)
  i >= 0 && i < arr.length ? arr[i] : DEFAULT_BODY
end

def _poke_body(i, b, arr)
  arr[i] = b if i >= 0 && i < arr.length
end

def _pair_inner(dt, j, n, bi, bodies)
  return bi if j >= n

  bj = _peek_body(j, bodies)
  dx = bi.x - bj.x
  dy = bi.y - bj.y
  dz = bi.z - bj.z
  d2 = dx * dx + dy * dy + dz * dz + 0.01
  inv_dist = 1.0 / Math.sqrt(d2)
  mag = dt * inv_dist * inv_dist * inv_dist
  bi2 = Body.new(
    bi.x,
    bi.y,
    bi.z,
    bi.vx - dx * bj.mass * mag,
    bi.vy - dy * bj.mass * mag,
    bi.vz - dz * bj.mass * mag,
    bi.mass
  )
  bj2 = Body.new(
    bj.x,
    bj.y,
    bj.z,
    bj.vx + dx * bi.mass * mag,
    bj.vy + dy * bi.mass * mag,
    bj.vz + dz * bi.mass * mag,
    bj.mass
  )
  _poke_body(j, bj2, bodies)
  _pair_inner(dt, j + 1, n, bi2, bodies)
end

def _pair_outer(dt, i, n, bodies)
  return if i >= n

  bi = _peek_body(i, bodies)
  bi2 = _pair_inner(dt, i + 1, n, bi, bodies)
  _poke_body(i, bi2, bodies)
  _pair_outer(dt, i + 1, n, bodies)
end

def _advance(dt, i, n, bodies)
  return if i >= n

  b = _peek_body(i, bodies)
  b2 = Body.new(
    b.x + dt * b.vx,
    b.y + dt * b.vy,
    b.z + dt * b.vz,
    b.vx,
    b.vy,
    b.vz,
    b.mass
  )
  _poke_body(i, b2, bodies)
  _advance(dt, i + 1, n, bodies)
end

def _step_loop(dt, s, max_s, n, bodies)
  return if s >= max_s

  _pair_outer(dt, 0, n, bodies)
  _advance(dt, 0, n, bodies)
  _step_loop(dt, s + 1, max_s, n, bodies)
end

def _energy(i, n, acc, bodies)
  return acc if i >= n

  b = _peek_body(i, bodies)
  ke = 0.5 * b.mass * (b.vx * b.vx + b.vy * b.vy + b.vz * b.vz)
  pos = b.x.abs + b.y.abs + b.z.abs
  _energy(i + 1, n, (acc + ke) + pos * 0.01, bodies)
end

def _step_nbody(dt, steps, initial)
  _run_st do
    n = initial.length
    bodies = initial.dup
    _step_loop(dt, 0, steps, n, bodies)
    _energy(0, n, 0.0, bodies)
  end
end

def makeAction(_size)
  bodies0 = Array.new(24) do |i|
    Body.new(
      Math.sin((i + 1) * 0.7) * 2.5,
      Math.cos((i + 1) * 1.1) * 2.5,
      Math.sin((i + 1) * 1.7) * 1.2,
      Math.cos((i + 1) * 0.5) * 0.2,
      Math.sin((i + 1) * 0.9) * 0.2,
      Math.cos((i + 1) * 1.3) * 0.1,
      0.5 + (i % 5) * 0.25
    )
  end.freeze

  ->(steps) {
    e = _step_nbody(0.01, steps, bodies0)
    _i32((e * 1000.0).floor % 1000003)
  }
end
