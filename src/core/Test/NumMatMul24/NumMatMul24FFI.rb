# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _run_st
  yield
end

def _peek_num(idx, arr)
  idx >= 0 && idx < arr.length ? arr[idx] : 0.0
end

def _poke_num(idx, val, arr)
  arr[idx] = val if idx >= 0 && idx < arr.length
end

def _j_loop(j, n, row_i, row_k, aik, b, c)
  return if j >= n

  old = _peek_num(row_i + j, c)
  _poke_num(row_i + j, old + aik * _peek_num(row_k + j, b), c)
  _j_loop(j + 1, n, row_i, row_k, aik, b, c)
end

def _k_loop(i, k, n, row_i, a, b, c)
  return if k >= n

  aik = _peek_num(row_i + k, a)
  _j_loop(0, n, row_i, k * n, aik, b, c)
  _k_loop(i, k + 1, n, row_i, a, b, c)
end

def _i_loop(i, n, a, b, c)
  return if i >= n

  _k_loop(i, 0, n, i * n, a, b, c)
  _i_loop(i + 1, n, a, b, c)
end

def _mat_mul(n, a, b)
  _run_st do
    c = Array.new(n * n, 0.0)
    _i_loop(0, n, a, b, c)
    c.reduce(0.0) { |acc, v| acc + v }
  end
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  total = n0 * n0
  a0 = Array.new(total) { |i| ((i * 13 + 5) % 23) * 0.25 }.freeze
  b0 = Array.new(total) { |i| ((i * 19 + 7) % 29) * 0.25 }.freeze

  ->(count) {
    ct = count * count
    lim = ct > 0 ? ct : 0
    sa = ct == a0.length ? a0 : a0.take(lim)
    sb = ct == b0.length ? b0 : b0.take(lim)
    s = _mat_mul(count, sa, sb)
    _i32((s * 10.0).floor % 1000003)
  }
end
