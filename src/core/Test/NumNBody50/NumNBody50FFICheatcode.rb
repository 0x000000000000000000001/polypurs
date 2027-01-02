# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(_size)
  init_x = Array.new(24) { |i| Math.sin((i + 1) * 0.7) * 2.5 }.freeze
  init_y = Array.new(24) { |i| Math.cos((i + 1) * 1.1) * 2.5 }.freeze
  init_z = Array.new(24) { |i| Math.sin((i + 1) * 1.7) * 1.2 }.freeze
  init_vx = Array.new(24) { |i| Math.cos((i + 1) * 0.5) * 0.2 }.freeze
  init_vy = Array.new(24) { |i| Math.sin((i + 1) * 0.9) * 0.2 }.freeze
  init_vz = Array.new(24) { |i| Math.cos((i + 1) * 1.3) * 0.1 }.freeze
  mass = Array.new(24) { |i| 0.5 + (i % 5) * 0.25 }.freeze

  ->(steps) {
    bx = init_x.dup
    by = init_y.dup
    bz = init_z.dup
    vx = init_vx.dup
    vy = init_vy.dup
    vz = init_vz.dup
    dt = 0.01

    s = 0
    while s < steps
      i = 0
      while i < 24
        bix = bx[i]
        biy = by[i]
        biz = bz[i]
        bvx = vx[i]
        bvy = vy[i]
        bvz = vz[i]
        bm = mass[i]
        j = i + 1
        while j < 24
          dx = bix - bx[j]
          dy = biy - by[j]
          dz = biz - bz[j]
          d2 = dx * dx + dy * dy + dz * dz + 0.01
          inv = 1.0 / Math.sqrt(d2)
          mag = dt * inv * inv * inv
          mj = mass[j]
          bvx -= dx * mj * mag
          bvy -= dy * mj * mag
          bvz -= dz * mj * mag
          vx[j] += dx * bm * mag
          vy[j] += dy * bm * mag
          vz[j] += dz * bm * mag
          j += 1
        end
        vx[i] = bvx
        vy[i] = bvy
        vz[i] = bvz
        i += 1
      end
      i = 0
      while i < 24
        bx[i] += dt * vx[i]
        by[i] += dt * vy[i]
        bz[i] += dt * vz[i]
        i += 1
      end
      s += 1
    end

    e = 0.0
    i = 0
    while i < 24
      ke = 0.5 * mass[i] * (vx[i] * vx[i] + vy[i] * vy[i] + vz[i] * vz[i])
      pos = bx[i].abs + by[i].abs + bz[i].abs
      e = (e + ke) + pos * 0.01
      i += 1
    end
    _i32((e * 1000.0).floor % 1000003)
  }
end
