# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (value, idx)| total + (1 + (idx % 2)) * value }
end

def makeAction(size)
  chunks = Array.new(size) { |i| Array.new(100) { |j| i * 100 + j + 1 }.freeze }.freeze

  lambda do |count|
    xs = count == chunks.length ? chunks : chunks[0, count]
    _weighted_checksum(xs.flatten(1))
  end
end
