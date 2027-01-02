# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def _sift_down(item_k, item_v, item_freq, item_tick, key_pos, sz, i)
  loop do
    l = (i << 1) + 1
    break if l >= sz

    s = l
    r = l + 1
    if r < sz && (item_freq[r] < item_freq[l] || (item_freq[r] == item_freq[l] && item_tick[r] < item_tick[l]))
      s = r
    end
    if item_freq[s] < item_freq[i] || (item_freq[s] == item_freq[i] && item_tick[s] < item_tick[i])
      ki = item_k[i]
      ks = item_k[s]
      item_k[i] = ks
      item_k[s] = ki
      tmp = item_v[i]
      item_v[i] = item_v[s]
      item_v[s] = tmp
      tmp = item_freq[i]
      item_freq[i] = item_freq[s]
      item_freq[s] = tmp
      tmp = item_tick[i]
      item_tick[i] = item_tick[s]
      item_tick[s] = tmp
      key_pos[ks] = i
      key_pos[ki] = s
      i = s
    else
      break
    end
  end
end

def _sift_up(item_k, item_v, item_freq, item_tick, key_pos, i)
  while i > 0
    p = (i - 1) >> 1
    if item_freq[i] < item_freq[p] || (item_freq[i] == item_freq[p] && item_tick[i] < item_tick[p])
      ki = item_k[i]
      kp = item_k[p]
      item_k[i] = kp
      item_k[p] = ki
      tmp = item_v[i]
      item_v[i] = item_v[p]
      item_v[p] = tmp
      tmp = item_freq[i]
      item_freq[i] = item_freq[p]
      item_freq[p] = tmp
      tmp = item_tick[i]
      item_tick[i] = item_tick[p]
      item_tick[p] = tmp
      key_pos[kp] = i
      key_pos[ki] = p
      i = p
    else
      break
    end
  end
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  op_is_put = Array.new(n0) { |i| i % 3 == 0 }.freeze
  op_k = Array.new(n0) { |i| (i * 29 + 7) % 180 }.freeze
  op_v = Array.new(n0) { |i| (i * 13 + 3) % 997 }.freeze

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    item_k = Array.new(128, 0)
    item_v = Array.new(128, 0)
    item_freq = Array.new(128, 0)
    item_tick = Array.new(128, 0)
    key_pos = {}

    sz = 0
    clk = 0
    acc = 0
    i = 0

    while i < lim
      k = op_k[i]
      found = key_pos[k]
      if !op_is_put[i]
        if found.nil?
          acc = (acc * 5 + 1) % MOD
        else
          acc = (acc * 5 + item_v[found]) % MOD
          clk += 1
          item_freq[found] += 1
          item_tick[found] = clk
          _sift_down(item_k, item_v, item_freq, item_tick, key_pos, sz, found)
        end
      else
        clk += 1
        v = op_v[i]
        if !found.nil?
          item_v[found] = v
          item_freq[found] += 1
          item_tick[found] = clk
          _sift_down(item_k, item_v, item_freq, item_tick, key_pos, sz, found)
        elsif sz >= 128
          key_pos.delete(item_k[0])
          item_k[0] = k
          item_v[0] = v
          item_freq[0] = 1
          item_tick[0] = clk
          key_pos[k] = 0
          _sift_down(item_k, item_v, item_freq, item_tick, key_pos, sz, 0)
        else
          idx = sz
          sz += 1
          item_k[idx] = k
          item_v[idx] = v
          item_freq[idx] = 1
          item_tick[idx] = clk
          key_pos[k] = idx
          _sift_up(item_k, item_v, item_freq, item_tick, key_pos, idx)
        end
      end
      i += 1
    end
    acc
  }
end
