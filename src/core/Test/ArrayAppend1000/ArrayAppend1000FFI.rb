# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (value, idx)| total + (1 + (idx % 2)) * value }
end

def makeAction(size)
  left = Array.new(size) { |i| i + 1 }.freeze
  right = Array.new(size) { |i| size + i + 1 }.freeze

  lambda do |count|
    l_slice = count == left.length ? left : left[0, count]
    r_slice = count == right.length ? right : right[0, count]
    _weighted_checksum(l_slice + r_slice)
  end
end
