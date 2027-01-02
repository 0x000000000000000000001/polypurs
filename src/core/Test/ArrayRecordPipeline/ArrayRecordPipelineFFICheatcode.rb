# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

STEP_WEIGHTS = [0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875, 1.0].freeze
TAG_OFFSETS = [3, 7, 11, 13, 17, 19, 23, 29].freeze

def makeAction(seed)
  seed_val = ((seed + 0x80000000) & 0xFFFFFFFF) - 0x80000000
  sw = STEP_WEIGHTS
  to = TAG_OFFSETS

  lambda do |rounds|
    c_act = Array.new(24, false)
    c_eng = Array.new(24, 0.0)
    c_tag = Array.new(24, 0)
    p_w = Array.new(24, 0.0)
    p_x = Array.new(24, 0.0)
    p_y = Array.new(24, 0.0)
    p_z = Array.new(24, 0.0)

    i = 0
    while i < 24
      c_act[i] = ((i + seed_val) & 1) == 0
      e = sw[(i * 5 + seed_val) & 7] + (((i + seed_val) & 2) == 0 ? 1.0 : -0.5)
      e -= 32.0 while e >= 16.0
      e += 32.0 while e < -16.0
      c_eng[i] = e
      c_tag[i] = (i * 13 + seed_val * 7) & 255

      w0 = sw[(i + seed_val) & 7]
      w1 = sw[(i * 3 + seed_val) & 7]
      v = w0 + 0.5
      v -= 32.0 if v >= 16.0
      p_w[i] = v
      v = w1 - 0.75
      v += 32.0 if v < -16.0
      p_x[i] = v
      p_y[i] = w0 - w1
      p_z[i] = w0 + w1 - 0.25
      i += 1
    end

    n_act = Array.new(24, false)
    n_eng = Array.new(24, 0.0)
    n_tag = Array.new(24, 0)
    np_w = Array.new(24, 0.0)
    np_x = Array.new(24, 0.0)
    np_y = Array.new(24, 0.0)
    np_z = Array.new(24, 0.0)

    rnd = 0
    while rnd < rounds
      i = 0
      while i < 24
        pi = i > 0 ? i - 1 : 23
        ni = i < 23 ? i + 1 : 0
        w = sw[(i + rnd) & 7]
        off = to[(i * 3 + rnd) & 7]
        act_i = c_act[i]
        e = if act_i
              c_eng[i] + w + c_eng[pi] - c_eng[ni]
            else
              c_eng[i] + c_eng[ni] - c_eng[pi] - w
            end
        e -= 32.0 while e >= 16.0
        e += 32.0 while e < -16.0
        t = (c_tag[i] ^ (c_tag[pi] + c_tag[ni] + off)) & 1023
        n_eng[i] = e
        n_tag[i] = t
        n_act[i] = (t & 1) == 0 || (act_i != c_act[ni])
        i += 1
      end

      c_act, n_act = n_act, c_act
      c_eng, n_eng = n_eng, c_eng
      c_tag, n_tag = n_tag, c_tag

      pivot = (rnd * 7) % 24
      c_act[pivot] = !c_act[pivot]
      pe = c_eng[pivot] + 0.375
      pe -= 32.0 while pe >= 16.0
      pe += 32.0 while pe < -16.0
      c_eng[pivot] = pe
      c_tag[pivot] = (((c_tag[pivot] ^ (rnd * 17)) + 0x80000000) & 0xFFFFFFFF) - 0x80000000

      i = 0
      while i < 24
        nb = i + 5
        nb -= 24 if nb >= 24
        ce = c_eng[i]
        bias = c_act[i] ? 0.25 : -0.125
        s = sw[(c_tag[i] + rnd) & 7]
        vw = p_w[i] + ce - p_z[nb] + bias
        vw -= 32.0 while vw >= 16.0
        vw += 32.0 while vw < -16.0
        vx = p_x[i] + p_w[nb] - p_y[i] + s
        vx -= 32.0 while vx >= 16.0
        vx += 32.0 while vx < -16.0
        vy = p_y[i] + p_x[nb] - p_z[i] - bias
        vy -= 32.0 while vy >= 16.0
        vy += 32.0 while vy < -16.0
        vz = p_z[i] + p_y[nb] - p_w[i] + ce
        vz -= 32.0 while vz >= 16.0
        vz += 32.0 while vz < -16.0
        np_w[i] = vw
        np_x[i] = vx
        np_y[i] = vy
        np_z[i] = vz
        i += 1
      end

      p_w, np_w = np_w, p_w
      p_x, np_x = np_x, p_x
      p_y, np_y = np_y, p_y
      p_z, np_z = np_z, p_z

      vw = p_w[pivot] + 0.5
      vw -= 32.0 while vw >= 16.0
      p_w[pivot] = vw
      vx = p_x[pivot] - 0.25
      vx += 32.0 while vx < -16.0
      p_x[pivot] = vx
      vy = p_y[pivot] + 0.125
      vy -= 32.0 while vy >= 16.0
      p_y[pivot] = vy
      vz = p_z[pivot] - 0.375
      vz += 32.0 while vz < -16.0
      p_z[pivot] = vz

      rnd += 1
    end

    acc = 0
    i = 0
    while i < 24
      e8 = (c_eng[i] * 8.0).floor
      b = c_act[i] ? 1 : 0
      tag = c_tag[i]
      lhs = ((acc * 31 + tag * 17 + e8 * 7 + b + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      rhs = ((tag * 131 + e8 + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      acc = (((lhs ^ rhs) + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      i += 1
    end

    i = 0
    while i < 24
      q = (
        (
          (p_w[i] * 8.0).floor * 3 +
          (p_x[i] * 8.0).floor * 5 +
          (p_y[i] * 8.0).floor * 7 +
          (p_z[i] * 8.0).floor * 11 +
          0x80000000
        ) & 0xFFFFFFFF
      ) - 0x80000000
      lhs = ((acc * 37 + q + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      rhs = ((q * 19 + 1 + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      acc = (((lhs ^ rhs) + 0x80000000) & 0xFFFFFFFF) - 0x80000000
      i += 1
    end

    acc
  end
end
