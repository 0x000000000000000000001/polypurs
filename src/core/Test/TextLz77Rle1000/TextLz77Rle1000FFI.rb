# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Lit = Data.define(:b)
Match = Data.define(:dist, :length)

def _match_len(data, p1, p2, n)
  acc = 0
  acc += 1 while acc < 18 && p2 + acc < n && data[p1 + acc] == data[p2 + acc]
  acc
end

def _compress(data)
  n = data.length
  out = []
  pos = 0
  while pos < n
    win_start = pos > 64 ? pos - 64 : 0
    best_dist = 0
    best_len = 0
    cur = win_start
    while cur < pos
      l = _match_len(data, cur, pos, n)
      if l > best_len
        best_dist = pos - cur
        best_len = l
      end
      cur += 1
    end
    if best_len >= 3
      out << Match.new(best_dist, best_len)
      pos += best_len
    else
      out << Lit.new(data[pos])
      pos += 1
    end
  end
  out.freeze
end

def _decompress(tokens)
  out = []
  tokens.each do |tok|
    if tok.is_a?(Lit)
      out << tok.b
    else
      dist = tok.dist
      tok.length.times { out << out[-dist] }
    end
  end
  out.freeze
end

def _checksum(xs)
  xs.reduce(0) { |acc, x| (acc * 31 + x) % 1000003 }
end

def makeAction(size)
  fixture = Array.new(size) do |i|
    blk = i % 32
    blk < 16 ? 65 + (blk % 6) : 65 + ((i * 7 + blk) % 12)
  end.freeze

  ->(count) do
    selected = count == fixture.length ? fixture : fixture.take(count).freeze
    toks = _compress(selected)
    rt = _decompress(toks)
    (toks.length * 17 + _checksum(rt)) % 1000003
  end
end
