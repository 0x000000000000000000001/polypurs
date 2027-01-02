# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  samples = Array.new(size)
  i = 0
  while i < size
    r = i & 3
    samples[i] = if r == 0
                   (i * 13 + 7).to_s
                 elsif r == 1
                   (-(i * 7 + 3)).to_s
                 elsif r == 2
                   "notanint#{i}"
                 else
                   (i * 5 + 11).to_s
                 end
    i += 1
  end

  ->(count) {
    acc = 0
    idx = 0
    while idx < count
      s = samples[idx]
      n = s.bytesize
      j = 0
      neg = false
      if n > 0 && s.getbyte(0) == 45
        neg = true
        j = 1
      end
      ok = j < n
      val = 0
      while j < n
        d = s.getbyte(j) - 48
        if d < 0 || d > 9
          ok = false
          break
        end
        val = val * 10 + d
        j += 1
      end
      if ok
        signed = neg ? -val : val
        if signed >= -2147483648 && signed <= 2147483647
          acc += signed
        else
          acc -= 1
        end
      else
        acc -= 1
      end
      idx += 1
    end
    acc
  }
end
