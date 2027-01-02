# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _to_i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(size)
  n = size > 0 ? size : 0
  txts = Array.new(n)
  pats = Array.new(n)
  s = 0
  while s < n
    txt = Array.new(100)
    i = 0
    while i < 100
      txt[i] = 2 + ((i * 3 + s) % 4)
      i += 1
    end
    pat = Array.new(66)
    j = 0
    while j < 66
      if j == 65 || (j % 11) == 0
        pat[j] = 0
      elsif (j % 7) == 0
        pat[j] = 1
      else
        extra = (s % 3) == 0 && j == 50 ? 1 : 0
        pat[j] = 2 + ((j * 3 + s + extra) % 4)
      end
      j += 1
    end
    txts[s] = txt
    pats[s] = pat
    s += 1
  end

  ->(count) do
    k = count < 0 ? 0 : (count > n ? n : count)
    acc = 0
    prev = Array.new(67, 0)
    curr = Array.new(67, 0)
    idx = 0
    while idx < k
      t = txts[idx]
      p = pats[idx]
      prev.fill(0)
      curr.fill(0)
      prev[0] = 1
      j = 1
      while j <= 66 && p[j - 1] == 0
        prev[j] = 1
        j += 1
      end
      i = 1
      while i <= 100
        curr[0] = 0
        tc = t[i - 1]
        left = 0
        j = 1
        while j <= 66
          pc = p[j - 1]
          ok = if pc == 0
                 prev[j] | left
               elsif pc == 1 || pc == tc
                 prev[j - 1]
               else
                 0
               end
          curr[j] = ok
          left = ok
          j += 1
        end
        tmp = prev
        prev = curr
        curr = tmp
        i += 1
      end
      acc = _to_i32(acc * 2 + (prev[66] != 0 ? 1 : 0))
      idx += 1
    end
    acc
  end
end
