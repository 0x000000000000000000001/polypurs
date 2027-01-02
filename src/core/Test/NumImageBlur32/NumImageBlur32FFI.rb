# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _run_st
  yield
end

def _peek_or(idx, arr)
  idx >= 0 && idx < arr.length ? arr[idx] : 0
end

def _poke(idx, val, arr)
  arr[idx] = val if idx >= 0 && idx < arr.length
end

def _blur_cols(x, x_end, r0, r1, r2, src, dst)
  return if x >= x_end

  p00 = _peek_or(r0 + x - 1, src)
  p01 = _peek_or(r0 + x, src)
  p02 = _peek_or(r0 + x + 1, src)
  p10 = _peek_or(r1 + x - 1, src)
  p11 = _peek_or(r1 + x, src)
  p12 = _peek_or(r1 + x + 1, src)
  p20 = _peek_or(r2 + x - 1, src)
  p21 = _peek_or(r2 + x, src)
  p22 = _peek_or(r2 + x + 1, src)
  v = (p00 + p01 * 2 + p02 + p10 * 2 + p11 * 4 + p12 * 2 + p20 + p21 * 2 + p22) >> 4
  _poke(r1 + x, v, dst)
  _blur_cols(x + 1, x_end, r0, r1, r2, src, dst)
end

def _blur_rows(y, y_end, sz, src, dst)
  return if y >= y_end

  _blur_cols(1, sz - 1, (y - 1) * sz, y * sz, (y + 1) * sz, src, dst)
  _blur_rows(y + 1, y_end, sz, src, dst)
end

def _sobel_cols(x, x_end, r0, r1, r2, acc, img_a)
  return acc if x >= x_end

  p00 = _peek_or(r0 + x - 1, img_a)
  p01 = _peek_or(r0 + x, img_a)
  p02 = _peek_or(r0 + x + 1, img_a)
  p10 = _peek_or(r1 + x - 1, img_a)
  p12 = _peek_or(r1 + x + 1, img_a)
  p20 = _peek_or(r2 + x - 1, img_a)
  p21 = _peek_or(r2 + x, img_a)
  p22 = _peek_or(r2 + x + 1, img_a)
  gx = (p02 + p12 * 2 + p22) - (p00 + p10 * 2 + p20)
  gy = (p20 + p21 * 2 + p22) - (p00 + p01 * 2 + p02)
  mag = gx.abs + gy.abs
  _sobel_cols(x + 1, x_end, r0, r1, r2, (acc * 3 + mag) % 1000003, img_a)
end

def _sobel_rows(y, y_end, sz, acc, img_a)
  return acc if y >= y_end

  acc2 = _sobel_cols(1, sz - 1, (y - 1) * sz, y * sz, (y + 1) * sz, acc, img_a)
  _sobel_rows(y + 1, y_end, sz, acc2, img_a)
end

def _filter_image(sz, img)
  _run_st do
    blur = Array.new(sz * sz, 0)
    _blur_rows(1, sz - 1, sz, img, blur)
    _sobel_rows(1, sz - 1, sz, 0, blur)
  end
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  total = n0 * n0
  img0 = Array.new(total) { |i| (i * 53 + 17) % 256 }.freeze

  ->(count) {
    ct = count * count
    sliced = ct == img0.length ? img0 : img0.take(ct > 0 ? ct : 0)
    _i32(_filter_image(count, sliced))
  }
end
