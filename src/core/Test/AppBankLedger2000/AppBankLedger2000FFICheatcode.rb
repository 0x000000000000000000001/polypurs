# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  names = Array.new(64) { |i| -"acct_#{i}" }
  t_kind = Array.new(size, 0)
  t_src = Array.new(size, "")
  t_dst = Array.new(size, "")
  t_amt = Array.new(size, 0)

  i = 0
  while i < size
    if i < 64
      t_kind[i] = 0
      t_src[i] = names[i]
      t_amt[i] = 500 + ((i * 37) % 500)
    else
      m = i % 5
      if m == 0
        t_kind[i] = 0
        t_src[i] = names[(i * 7) & 63]
        t_amt[i] = 50 + ((i * 13) % 200)
      elsif m == 1
        t_kind[i] = 1
        t_src[i] = names[(i * 11) & 63]
        t_amt[i] = 30 + ((i * 17) % 300)
      else
        t_kind[i] = 2
        t_src[i] = names[(i * 13 + 3) & 63]
        t_dst[i] = names[(i * 29 + 7) & 63]
        t_amt[i] = 20 + ((i * 19) % 180)
      end
    end
    i += 1
  end

  lambda do |count|
    bals = {}
    rej = 0
    fees = 0
    idx = 0
    while idx < count
      k = t_kind[idx]
      if k == 0
        src = t_src[idx]
        bals[src] = (bals[src] || 0) + t_amt[idx]
      elsif k == 1
        src = t_src[idx]
        amt = t_amt[idx]
        cur = bals[src] || 0
        if cur < amt
          rej += 1
        else
          bals[src] = cur - amt
        end
      else
        amt = t_amt[idx]
        fee = amt / 50
        fee = 1 if fee < 1
        src = t_src[idx]
        dst = t_dst[idx]
        cur_s = bals[src] || 0
        if src == dst || cur_s < amt + fee
          rej += 1
        else
          bals[src] = cur_s - amt - fee
          bals[dst] = (bals[dst] || 0) + amt
          fees = (fees + fee) % MOD
        end
      end
      idx += 1
    end

    keys = bals.keys.sort!
    bsum = 0
    j = 0
    klen = keys.length
    while j < klen
      bsum = (bsum * 3 + bals[keys[j]]) % MOD
      j += 1
    end
    (bsum + fees * 7 + rej * 19) % MOD
  end
end
