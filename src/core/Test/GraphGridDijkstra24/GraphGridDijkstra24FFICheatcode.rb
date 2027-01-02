# frozen_string_literal: true

# Imperative native Ruby implementation with inline binary min-heap;
# preparation is outside the timed action.

def makeAction(size)
  fixture_size = size > 0 ? size.to_i : 0
  total0 = fixture_size * fixture_size
  weights = Array.new(total0) { |i| 1 + ((i * 29 + 13) % 19) }

  ->(count) do
    sz = count < 0 ? 0 : (count > fixture_size ? fixture_size : count.to_i)
    return 0 if sz == 0

    total = sz * sz
    dist = Array.new(total, 1_000_000_000)
    cap = total * 4 + 4
    hd = Array.new(cap, 0)
    hn = Array.new(cap, 0)
    w0 = weights[0]
    dist[0] = w0
    hd[0] = w0
    hn[0] = 0
    hsz = 1
    nbs = Array.new(4, 0)

    while hsz > 0
      d = hd[0]
      u = hn[0]
      hsz -= 1
      if hsz > 0
        hd[0] = hd[hsz]
        hn[0] = hn[hsz]
        idx = 0
        loop do
          l = (idx << 1) + 1
          break if l >= hsz

          s = l
          r_idx = l + 1
          s = r_idx if r_idx < hsz && hd[r_idx] < hd[l]
          if hd[s] < hd[idx]
            td = hd[idx]
            hd[idx] = hd[s]
            hd[s] = td
            tn = hn[idx]
            hn[idx] = hn[s]
            hn[s] = tn
            idx = s
          else
            break
          end
        end
      end
      next if d > dist[u]

      r = u / sz
      c = u - r * sz
      nn = 0
      if r > 0
        nbs[nn] = u - sz
        nn += 1
      end
      if r + 1 < sz
        nbs[nn] = u + sz
        nn += 1
      end
      if c > 0
        nbs[nn] = u - 1
        nn += 1
      end
      if c + 1 < sz
        nbs[nn] = u + 1
        nn += 1
      end

      k = 0
      while k < nn
        v = nbs[k]
        nd = d + weights[v]
        if nd < dist[v]
          dist[v] = nd
          idx = hsz
          hsz += 1
          hd[idx] = nd
          hn[idx] = v
          while idx > 0
            p_idx = (idx - 1) >> 1
            if hd[idx] < hd[p_idx]
              td = hd[idx]
              hd[idx] = hd[p_idx]
              hd[p_idx] = td
              tn = hn[idx]
              hn[idx] = hn[p_idx]
              hn[p_idx] = tn
              idx = p_idx
            else
              break
            end
          end
        end
        k += 1
      end
    end

    acc = 0
    i = 0
    while i < total
      acc = (acc * 7 + dist[i]) % 1_000_003
      i += 1
    end
    acc
  end
end
