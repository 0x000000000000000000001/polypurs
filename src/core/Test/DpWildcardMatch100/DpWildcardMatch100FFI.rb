# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Pair = Data.define(:txt, :pat)

def _to_i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _mk_pair(seed)
  txt = Array.new(100) { |i| 2 + ((i * 3 + seed) % 4) }.freeze
  pat = Array.new(66) do |j|
    if j == 65 || (j % 11) == 0
      0
    elsif (j % 7) == 0
      1
    else
      extra = (seed % 3) == 0 && j == 50 ? 1 : 0
      2 + ((j * 3 + seed + extra) % 4)
    end
  end.freeze
  Pair.new(txt, pat)
end

def _init_stars(pat)
  pat.reduce([true, [true].freeze]) do |(all_prev, row), pc|
    all_ok = all_prev && pc == 0
    [all_ok, (row + [all_ok]).freeze]
  end[1]
end

def _next_row(tc, pat, prev)
  pat.each_with_index.reduce([false, [false].freeze]) do |(left, row), (pc, idx)|
    ok = if pc == 0
           prev[idx + 1] || left
         elsif pc == 1 || pc == tc
           prev[idx]
         else
           false
         end
    [ok, (row + [ok]).freeze]
  end[1]
end

def _wildcard_match(text, pat)
  m = pat.length
  init_prev = _init_stars(pat)
  final_prev = text.reduce(init_prev) { |prev, tc| _next_row(tc, pat, prev) }
  m < final_prev.length ? final_prev[m] : false
end

def makeAction(size)
  n = size > 0 ? size : 0
  pairs = Array.new(n) { |s| _mk_pair(s) }.freeze

  ->(count) do
    total = pairs.length
    k = count < 0 ? 0 : (count > total ? total : count)
    seq = k == total ? pairs : pairs[0, k]
    seq.reduce(0) do |acc, pair|
      _to_i32(acc * 2 + (_wildcard_match(pair.txt, pair.pat) ? 1 : 0))
    end
  end
end
