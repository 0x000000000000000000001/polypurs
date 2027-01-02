# frozen_string_literal: true

# Imperative native Ruby implementation with inline binary min-heap;
# preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size.to_i : 0
  syms = Array.new(n0) { |i| (i * 37 + 11) % 256 }

  ->(count) do
    k = count < 0 ? 0 : (count > n0 ? n0 : count.to_i)
    freqs = Array.new(256, 0)
    i = 0
    while i < k
      freqs[syms[i]] += 1
      i += 1
    end

    nw = Array.new(512, 0)
    nsym = Array.new(512, 0)
    nl = Array.new(512, -1)
    nr = Array.new(512, -1)
    heap = Array.new(256, 0)
    np = 0
    hsz = 0

    i = 0
    while i < 256
      w = freqs[i]
      if w > 0
        nw[np] = w
        nsym[np] = i
        idx = hsz
        hsz += 1
        heap[idx] = np
        np += 1
        while idx > 0
          p_idx = (idx - 1) >> 1
          if nw[heap[idx]] < nw[heap[p_idx]]
            t = heap[idx]
            heap[idx] = heap[p_idx]
            heap[p_idx] = t
            idx = p_idx
          else
            break
          end
        end
      end
      i += 1
    end

    bits = 0
    if hsz > 0
      while hsz > 1
        a = heap[0]
        hsz -= 1
        heap[0] = heap[hsz]
        idx = 0
        loop do
          l = (idx << 1) + 1
          break if l >= hsz

          s = l
          r_idx = l + 1
          s = r_idx if r_idx < hsz && nw[heap[r_idx]] < nw[heap[l]]
          if nw[heap[s]] < nw[heap[idx]]
            t = heap[idx]
            heap[idx] = heap[s]
            heap[s] = t
            idx = s
          else
            break
          end
        end

        b = heap[0]
        hsz -= 1
        heap[0] = heap[hsz]
        if hsz > 0
          idx = 0
          loop do
            l = (idx << 1) + 1
            break if l >= hsz

            s = l
            r_idx = l + 1
            s = r_idx if r_idx < hsz && nw[heap[r_idx]] < nw[heap[l]]
            if nw[heap[s]] < nw[heap[idx]]
              t = heap[idx]
              heap[idx] = heap[s]
              heap[s] = t
              idx = s
            else
              break
            end
          end
        end

        nw[np] = nw[a] + nw[b]
        nsym[np] = -1
        nl[np] = a
        nr[np] = b
        idx = hsz
        hsz += 1
        heap[idx] = np
        np += 1
        while idx > 0
          p_idx = (idx - 1) >> 1
          if nw[heap[idx]] < nw[heap[p_idx]]
            t = heap[idx]
            heap[idx] = heap[p_idx]
            heap[p_idx] = t
            idx = p_idx
          else
            break
          end
        end
      end

      stk_n = Array.new(512, 0)
      stk_d = Array.new(512, 0)
      stk_n[0] = heap[0]
      stk_d[0] = 0
      sp = 1
      while sp > 0
        sp -= 1
        node = stk_n[sp]
        depth = stk_d[sp]
        left = nl[node]
        if left < 0
          bits = (bits + nw[node] * depth + nsym[node]) % 1_000_003
        else
          nd = depth + 1
          stk_n[sp] = nr[node]
          stk_d[sp] = nd
          sp += 1
          stk_n[sp] = left
          stk_d[sp] = nd
          sp += 1
        end
      end
    end

    acc = bits
    i = 0
    while i < 256
      acc = (acc * 3 + freqs[i]) % 1_000_003
      i += 1
    end
    acc
  end
end
