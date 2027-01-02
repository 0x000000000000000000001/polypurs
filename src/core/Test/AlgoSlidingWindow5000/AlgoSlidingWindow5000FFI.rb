# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

SWState = Data.define(:i, :hd, :tl, :acc)
LRState = Data.define(:i, :sp, :best)

def _pop_back(xs, hd, tl, v, deq)
  tl -= 1 while tl > hd && xs[deq[tl - 1]] <= v
  tl
end

def _sw_step(k, n, xs, deq, st)
  i = st.i
  return [true, st.acc] if i >= n

  v = xs[i]
  hd = st.hd
  tl = st.tl
  hd1 = hd < tl && deq[hd] <= i - k ? hd + 1 : hd
  tl1 = _pop_back(xs, hd1, tl, v, deq)
  deq[tl1] = i
  tl2 = tl1 + 1
  acc1 = i >= k - 1 ? (st.acc + xs[deq[hd1]]) % MOD : st.acc
  [false, SWState.new(i + 1, hd1, tl2, acc1)]
end

def _sliding_window_max(k, xs)
  n = xs.length
  deq = Array.new(n, 0)
  st = SWState.new(0, 0, 0, 0)
  loop do
    done, res = _sw_step(k, n, xs, deq, st)
    return res if done

    st = res
  end
end

def _pop_loop(heights, i, h, sp, best, stk)
  while sp > 0
    top_idx = stk[sp - 1]
    top_h = heights[top_idx]
    if top_h > h
      sp -= 1
      width = sp == 0 ? i : i - stk[sp - 1] - 1
      area = top_h * width
      best = area if area > best
    else
      break
    end
  end
  [sp, best]
end

def _lr_step(n, heights, stk, st)
  i = st.i
  return [true, st.best] if i > n

  h = i < n ? heights[i] : 0
  sp1, best1 = _pop_loop(heights, i, h, st.sp, st.best, stk)
  stk[sp1] = i
  [false, LRState.new(i + 1, sp1 + 1, best1)]
end

def _largest_rect(heights)
  n = heights.length
  stk = Array.new(n + 1, 0)
  st = LRState.new(0, 0, 0)
  loop do
    done, res = _lr_step(n, heights, stk, st)
    return res if done

    st = res
  end
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  xs = Array.new(n0) { |i| 1 + ((i * 73 + 19) % 1000) }.freeze

  lambda do |count|
    arr = if count == xs.length
            xs
          elsif count <= 0
            [].freeze
          else
            xs[0, count].freeze
          end
    s1 = _sliding_window_max(64, arr)
    s2 = _largest_rect(arr)
    (s1 + s2) % MOD
  end
end
