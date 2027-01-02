# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  word_off = Array.new(n0, 0)
  word_len = Array.new(n0, 0)
  total_chars = 0
  i = 0
  while i < n0
    word_off[i] = total_chars
    wlen = 4 + (i % 5)
    word_len[i] = wlen
    total_chars += wlen
    i += 1
  end
  word_data = Array.new(total_chars, 0)
  i = 0
  while i < n0
    off = word_off[i]
    wlen = word_len[i]
    j = 0
    while j < wlen
      word_data[off + j] = (i * (j + 3) + j * 5 + 1) % 8
      j += 1
    end
    i += 1
  end
  word_off.freeze
  word_len.freeze
  word_data.freeze

  lambda do |count|
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    # Node 0 is root and allocated children start at 1, so 0 denotes empty slot.
    max_nodes = lim * 8 + 1
    children = Array.new(max_nodes * 8, 0)
    counts = Array.new(max_nodes, 0)
    next_node = 1

    idx = 0
    while idx < lim
      node = 0
      off = word_off[idx]
      fin = off + word_len[idx]
      p_idx = off
      while p_idx < fin
        slot = (node << 3) | word_data[p_idx]
        nxt = children[slot]
        if nxt == 0
          nxt = next_node
          next_node += 1
          children[slot] = nxt
          counts[nxt] = 1
        else
          counts[nxt] += 1
        end
        node = nxt
        p_idx += 1
      end
      idx += 1
    end

    acc = 0
    idx = 0
    while idx < lim
      node = 0
      s = 0
      off = word_off[idx]
      fin = off + word_len[idx]
      p_idx = off
      while p_idx < fin
        nxt = children[(node << 3) | word_data[p_idx]]
        break if nxt == 0

        s += counts[nxt]
        node = nxt
        p_idx += 1
      end
      acc = (acc * 7 + s) % 1000003
      idx += 1
    end
    _i32(acc)
  end
end
