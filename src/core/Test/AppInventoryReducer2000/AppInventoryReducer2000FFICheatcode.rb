# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  a_tag = Array.new(size, 0)
  a_a = Array.new(size, 0)
  a_b = Array.new(size, 0)
  a_c = Array.new(size, 0)
  a_d = Array.new(size, 0)
  a_s = Array.new(size, "")

  i = 0
  while i < size
    if i < 64
      a_tag[i] = 0
      a_a[i] = i
      a_b[i] = 100 + ((i * 37) % 900)
      a_c[i] = i % 6
      a_d[i] = i & 15
      a_s[i] = -"sku_#{i}"
    else
      sku = (i * 23 + 7) & 63
      case i % 10
      when 0
        a_tag[i] = 1
        a_a[i] = sku
        a_b[i] = 1 + (i % 12)
      when 1
        a_tag[i] = 2
        a_a[i] = sku
        a_b[i] = 1 + (i % 7)
      when 2
        a_tag[i] = 3
        a_a[i] = sku
        a_b[i] = 1 + (i % 5)
      when 3
        a_tag[i] = 4
        a_a[i] = sku
        a_b[i] = 1 + (i & 3)
      when 4
        a_tag[i] = 5
        a_a[i] = sku
        a_b[i] = 120 + ((i * 19) % 800)
      when 5
        a_tag[i] = 6
        a_a[i] = sku
        a_b[i] = (i * 5) & 15
      when 6
        a_tag[i] = 7
        a_a[i] = sku
        a_s[i] = -"rn_#{i % 31}"
      when 7
        a_tag[i] = 2
        a_a[i] = sku
        a_b[i] = 2
      when 8
        if i % 40 == 8
          a_tag[i] = 8
          a_a[i] = i % 6
          a_b[i] = 5
        else
          a_tag[i] = 1
          a_a[i] = sku
          a_b[i] = 3
        end
      else
        a_tag[i] = 9
        a_a[i] = i % 97
      end
    end
    i += 1
  end

  lambda do |count|
    sku_to_idx = {}
    skus = []
    qty = []
    res = []
    price = []
    bin_arr = []
    cat = []
    name = []
    item_count = 0
    rev = 0
    aud = 0

    step = 0
    while step < count
      case a_tag[step]
      when 0
        k = a_a[step]
        idx = sku_to_idx[k]
        if idx.nil?
          idx = item_count
          item_count += 1
          sku_to_idx[k] = idx
          skus << k
          qty << 10
          res << 0
          price << a_b[step]
          cat << a_c[step]
          bin_arr << a_d[step]
          name << a_s[step]
        else
          qty[idx] = 10
          res[idx] = 0
          price[idx] = a_b[step]
          cat[idx] = a_c[step]
          bin_arr[idx] = a_d[step]
          name[idx] = a_s[step]
        end
      when 1
        idx = sku_to_idx[a_a[step]]
        qty[idx] += a_b[step] unless idx.nil?
      when 2
        idx = sku_to_idx[a_a[step]]
        unless idx.nil?
          avail = qty[idx] - res[idx]
          d = a_b[step]
          sold = avail < d ? avail : d
          if sold > 0
            qty[idx] -= sold
            rev = (rev + sold * price[idx]) % MOD
          end
        end
      when 3
        idx = sku_to_idx[a_a[step]]
        unless idx.nil?
          av = qty[idx] - res[idx]
          d = a_b[step]
          res[idx] += d < av ? d : av
        end
      when 4
        idx = sku_to_idx[a_a[step]]
        unless idx.nil?
          r = res[idx]
          d = a_b[step]
          res[idx] -= d < r ? d : r
        end
      when 5
        idx = sku_to_idx[a_a[step]]
        price[idx] = a_b[step] unless idx.nil?
      when 6
        idx = sku_to_idx[a_a[step]]
        bin_arr[idx] = a_b[step] unless idx.nil?
      when 7
        idx = sku_to_idx[a_a[step]]
        name[idx] = a_s[step] unless idx.nil?
      when 8
        target_cat = a_a[step]
        mult = 100 - a_b[step]
        j = 0
        while j < item_count
          if cat[j] == target_cat
            np = (price[j] * mult) / 100
            price[j] = np < 10 ? 10 : np
          end
          j += 1
        end
      else
        aud = (aud + a_a[step] + item_count) % MOD
      end
      step += 1
    end

    order = Array.new(item_count) { |j| j }
    order.sort! { |x, y| skus[x] <=> skus[y] }
    sh = 0
    j = 0
    while j < item_count
      idx = order[j]
      sh = (sh * 7 + qty[idx] * 3 + res[idx] + price[idx] + bin_arr[idx]) % MOD
      j += 1
    end
    (rev + aud * 13 + sh) % MOD
  end
end
