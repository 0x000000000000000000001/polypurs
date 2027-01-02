# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture_n = size > 0 ? size.to_i : 0
  total_edges = fixture_n * 3
  eu = Array.new(total_edges, 0)
  ev = Array.new(total_edges, 0)
  ew = Array.new(total_edges, 0)
  k = 0
  u0 = 0
  while u0 < fixture_n
    eu[k] = u0
    ev[k] = (u0 + 1) % fixture_n
    ew[k] = 1 + ((u0 * 17 + 3) % 997)
    k += 1

    eu[k] = u0
    ev[k] = (u0 * 7 + 13) % fixture_n
    ew[k] = 1 + ((u0 * 31 + 11) % 997)
    k += 1

    eu[k] = u0
    ev[k] = (u0 * 13 + 29) % fixture_n
    ew[k] = 1 + ((u0 * 47 + 5) % 997)
    k += 1
    u0 += 1
  end

  ->(count) do
    n = count < 0 ? 0 : (count > fixture_n ? fixture_n : count.to_i)
    return 0 if n <= 1

    m = n * 3
    if m <= 0x100000
      shift = 20
      mask = 0xFFFFF
    else
      shift = 32
      mask = 0xFFFFFFFF
    end
    order = Array.new(m)
    i = 0
    while i < m
      order[i] = (ew[i] << shift) | i
      i += 1
    end
    order.sort!

    par = Array.new(n) { |idx| idx }
    rnk = Array.new(n, 0)
    total = 0
    taken = 0
    limit = n - 1
    i = 0
    while i < m && taken < limit
      idx = order[i] & mask
      u = eu[idx]
      v = ev[idx]
      if u < n && v < n
        ru = u
        while par[ru] != ru
          par[ru] = par[par[ru]]
          ru = par[ru]
        end
        rv = v
        while par[rv] != rv
          par[rv] = par[par[rv]]
          rv = par[rv]
        end
        if ru != rv
          if rnk[ru] < rnk[rv]
            par[ru] = rv
          elsif rnk[ru] > rnk[rv]
            par[rv] = ru
          else
            par[rv] = ru
            rnk[ru] += 1
          end
          total = (total + ew[idx]) % 1_000_003
          taken += 1
        end
      end
      i += 1
    end
    (total * 13 + taken) % 1_000_003
  end
end
