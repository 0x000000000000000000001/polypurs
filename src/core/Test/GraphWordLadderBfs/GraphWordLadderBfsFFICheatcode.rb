# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

ALPHABET = %w[a b c d].freeze

def makeAction(size)
  n0 = size > 0 ? size.to_i : 0
  words = []
  i = 0
  while i < n0
    if ((i * 7 + 3) % 10) < 7 || i == 0 || i == n0 - 1
      words << "#{ALPHABET[(i >> 6) & 3]}#{ALPHABET[(i >> 4) & 3]}#{ALPHABET[(i >> 2) & 3]}#{ALPHABET[i & 3]}"
    end
    i += 1
  end
  total_words = words.length

  ->(count) {
    return 0 if count <= 0

    nw = count < total_words ? count.to_i : total_words
    return 0 if nw == 0

    word_to_idx = {}
    idx = 0
    while idx < nw
      word_to_idx[words[idx]] = idx
      idx += 1
    end

    dist = Array.new(nw, -1)
    q = Array.new(nw, 0)
    qh = 0
    qt = 0

    start = word_to_idx["aaaa"]
    if start
      dist[start] = 0
      q[qt] = start
      qt += 1
    end

    while qh < qt
      u = q[qh]
      qh += 1
      w = words[u]
      next_d = dist[u] + 1
      pos = 0
      while pos < 4
        orig = w[pos]
        pre = w[0, pos]
        suf = w[(pos + 1)..]
        ai = 0
        while ai < 4
          ch = ALPHABET[ai]
          if ch != orig
            v = word_to_idx["#{pre}#{ch}#{suf}"]
            if v && dist[v] < 0
              dist[v] = next_d
              q[qt] = v
              qt += 1
            end
          end
          ai += 1
        end
        pos += 1
      end
    end

    total = 0
    idx = 0
    while idx < nw
      d = dist[idx]
      total = (total * 31 + d + 1) % 1000003 if d >= 0
      idx += 1
    end
    total
  }
end
