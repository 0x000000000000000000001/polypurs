# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Point = Data.define(:x, :y)
ZERO_PT = Point.new(0.0, 0.0)

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _run_st
  yield
end

def _at_pt(i, arr)
  i >= 0 && i < arr.length ? arr[i] : ZERO_PT
end

def _peek_num(i, arr)
  i >= 0 && i < arr.length ? arr[i] : 0.0
end

def _poke_num(i, v, arr)
  arr[i] = v if i >= 0 && i < arr.length
end

def _peek_int(i, arr)
  i >= 0 && i < arr.length ? arr[i] : 0
end

def _poke_int(i, v, arr)
  arr[i] = v if i >= 0 && i < arr.length
end

def _reset_acc(c, k, sx, sy, cnt)
  return if c >= k

  _poke_num(c, 0.0, sx)
  _poke_num(c, 0.0, sy)
  _poke_int(c, 0, cnt)
  _reset_acc(c + 1, k, sx, sy, cnt)
end

def _find_nearest(c, k, px, py, best_c, best_d, cx, cy)
  return best_c if c >= k

  mx = _peek_num(c, cx)
  my = _peek_num(c, cy)
  dx = px - mx
  dy = py - my
  d = dx * dx + dy * dy
  if d < best_d
    _find_nearest(c + 1, k, px, py, c, d, cx, cy)
  else
    _find_nearest(c + 1, k, px, py, best_c, best_d, cx, cy)
  end
end

def _assign_all(i, n, k, pts, cx, cy, sx, sy, cnt)
  return if i >= n

  p = _at_pt(i, pts)
  best = _find_nearest(0, k, p.x, p.y, 0, 1.0e18, cx, cy)
  old_x = _peek_num(best, sx)
  old_y = _peek_num(best, sy)
  old_c = _peek_int(best, cnt)
  _poke_num(best, old_x + p.x, sx)
  _poke_num(best, old_y + p.y, sy)
  _poke_int(best, old_c + 1, cnt)
  _assign_all(i + 1, n, k, pts, cx, cy, sx, sy, cnt)
end

def _update_centroids(c, k, cx, cy, sx, sy, cnt)
  return if c >= k

  count = _peek_int(c, cnt)
  if count > 0
    ax = _peek_num(c, sx)
    ay = _peek_num(c, sy)
    inv = 1.0 / count
    _poke_num(c, ax * inv, cx)
    _poke_num(c, ay * inv, cy)
  end
  _update_centroids(c + 1, k, cx, cy, sx, sy, cnt)
end

def _iter_loop(it, max_it, n, k, pts, cx, cy, sx, sy, cnt)
  return if it >= max_it

  _reset_acc(0, k, sx, sy, cnt)
  _assign_all(0, n, k, pts, cx, cy, sx, sy, cnt)
  _update_centroids(0, k, cx, cy, sx, sy, cnt)
  _iter_loop(it + 1, max_it, n, k, pts, cx, cy, sx, sy, cnt)
end

def _sum_centroids(c, k, acc, cx, cy)
  return acc if c >= k

  mx = _peek_num(c, cx)
  my = _peek_num(c, cy)
  _sum_centroids(c + 1, k, (acc + mx * (c + 1)) + my * 2.0, cx, cy)
end

def _kmeans(k, iters, pts)
  _run_st do
    n = pts.length
    cx = Array.new(k) { |i| _at_pt(i * 19, pts).x }
    cy = Array.new(k) { |i| _at_pt(i * 19, pts).y }
    sx = Array.new(k, 0.0)
    sy = Array.new(k, 0.0)
    cnt = Array.new(k, 0)
    _iter_loop(0, iters, n, k, pts, cx, cy, sx, sy, cnt)
    _sum_centroids(0, k, 0.0, cx, cy)
  end
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  pts0 = Array.new(n0) do |i|
    Point.new(
      ((i % 8) % 4) * 10.0 + (((i * 37 + 11) % 29) - 14) * 0.25,
      ((i % 8) / 4) * 10.0 + (((i * 53 + 7) % 29) - 14) * 0.25
    )
  end.freeze

  ->(count) {
    sliced = count == pts0.length ? pts0 : pts0.take(count > 0 ? count : 0)
    s = _kmeans(8, 15, sliced)
    _i32(((s * 100.0).floor + 1000003) % 1000003)
  }
end
