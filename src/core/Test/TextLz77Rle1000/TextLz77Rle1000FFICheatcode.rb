# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = Array.new(size) do |i|
    blk = i & 31
    blk < 16 ? 65 + (blk % 6) : 65 + ((i * 7 + blk) % 12)
  end.freeze

  ->(count) do
    t_is_match = Array.new(count, 0)
    t_a = Array.new(count, 0)
    t_b = Array.new(count, 0)
    t_len = 0

    pos = 0
    while pos < count
      start = pos > 64 ? pos - 64 : 0
      best_dist = 0
      best_len = 0
      first = fixture[pos]
      max_l = count - pos
      max_l = 18 if max_l > 18
      cur = start
      while cur < pos
        if fixture[cur] == first
          l = 1
          l += 1 while l < max_l && fixture[cur + l] == fixture[pos + l]
          if l > best_len
            best_len = l
            best_dist = pos - cur
          end
        end
        cur += 1
      end
      if best_len >= 3
        t_is_match[t_len] = 1
        t_a[t_len] = best_dist
        t_b[t_len] = best_len
        t_len += 1
        pos += best_len
      else
        t_is_match[t_len] = 0
        t_a[t_len] = first
        t_b[t_len] = 0
        t_len += 1
        pos += 1
      end
    end

    out = Array.new(count, 0)
    out_len = 0
    i = 0
    while i < t_len
      if t_is_match[i] == 0
        out[out_len] = t_a[i]
        out_len += 1
      else
        dist = t_a[i]
        ln = t_b[i]
        k = 0
        while k < ln
          out[out_len] = out[out_len - dist]
          out_len += 1
          k += 1
        end
      end
      i += 1
    end

    ck = 0
    i = 0
    while i < out_len
      ck = (ck * 31 + out[i]) % 1000003
      i += 1
    end
    (t_len * 17 + ck) % 1000003
  end
end
