# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (value, idx)| total + (1 + (idx % 2)) * value }
end

def _nub(xs)
  indexed = xs.each_with_index.map { |v, i| [i, v] }.sort_by { |p| [p[1], p[0]] }
  dedup = indexed.each_with_index.filter_map do |pair, i|
    pair if i == 0 || pair[1] != indexed[i - 1][1]
  end
  dedup.sort_by { |p| p[0] }.map { |p| p[1] }
end

def makeAction(size)
  inp = Array.new(size) { |i| (i * 37 + 13) % 251 }.freeze

  lambda do |count|
    xs = count == inp.length ? inp : inp[0, count]
    _weighted_checksum(_nub(xs))
  end
end
