# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  n0 = size > 0 ? size : 0
  xs = Array.new(n0) { |i| 1 + ((i * 73 + 19) % 1000) }

  lambda do |count|
    lim = if count < 0
            0
          elsif count > n0
            n0
          else
            count
          end

    deq = Array.new(lim, 0)
    hd = 0
    tl = 0
    s1 = 0
    i = 0
    while i < lim
      v = xs[i]
      hd += 1 if hd < tl && deq[hd] <= i - 64
      tl -= 1 while tl > hd && xs[deq[tl - 1]] <= v
      deq[tl] = i
      tl += 1
      s1 = (s1 + xs[deq[hd]]) % MOD if i >= 63
      i += 1
    end

    stk = Array.new(lim + 1, 0)
    sp = 0
    best = 0
    i = 0
    while i <= lim
      h = i < lim ? xs[i] : 0
      while sp > 0 && xs[stk[sp - 1]] > h
        sp -= 1
        th = xs[stk[sp]]
        width = sp > 0 ? i - stk[sp - 1] - 1 : i
        area = th * width
        best = area if area > best
      end
      stk[sp] = i
      sp += 1
      i += 1
    end

    (s1 + best) % MOD
  end
end
