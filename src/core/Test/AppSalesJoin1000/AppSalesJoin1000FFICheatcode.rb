# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  p_id = Array.new(100, 0)
  p_cat = Array.new(100, 0)
  p_price = Array.new(100, 0)
  p_margin = Array.new(100, 0)

  i = 0
  while i < 100
    cost = 20 + ((i * 19 + 5) % 180)
    price = cost + 10 + ((i * 13) % 90)
    p_id[i] = i
    p_cat[i] = i % 10
    p_price[i] = price
    p_margin[i] = price - cost
    i += 1
  end

  s_prod_id = Array.new(size) { |k| (k * 37 + 11) % 120 }
  s_region = Array.new(size) { |k| (k * 7 + 3) & 7 }
  s_qty = Array.new(size) { |k| 1 + ((k * 5) % 12) }

  lambda do |count|
    prod_map = {}
    j = 0
    while j < 100
      prod_map[p_id[j]] = j
      j += 1
    end

    group_map = {}
    groups = []
    idx = 0
    while idx < count
      pi = prod_map[s_prod_id[idx]]
      if pi
        reg = s_region[idx]
        cat = p_cat[pi]
        gk = (reg << 16) | cat
        q = s_qty[idx]
        rev = q * p_price[pi]
        prof = q * p_margin[pi]
        g = group_map[gk]
        if g
          g[2] += rev
          g[3] += prof
          g[4] += q
        else
          ng = [reg, cat, rev, prof, q]
          group_map[gk] = ng
          groups << ng
        end
      end
      idx += 1
    end

    groups.sort! do |a, b|
      cmp = b[3] <=> a[3]
      if cmp != 0
        cmp
      else
        cmp = a[0] <=> b[0]
        cmp != 0 ? cmp : (a[1] <=> b[1])
      end
    end

    acc = 0
    k = 0
    glen = groups.length
    while k < glen
      g = groups[k]
      acc = (acc * 31 + g[2] + g[3] * 3 + g[4]) % MOD
      k += 1
    end
    acc
  end
end
