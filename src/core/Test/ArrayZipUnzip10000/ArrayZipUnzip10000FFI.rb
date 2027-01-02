# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (value, idx)| total + (1 + (idx % 2)) * value }
end

def makeAction(size)
  xs0 = Array.new(size) { |i| i + 1 }.freeze
  ys0 = xs0.map { |x| (x % 500) + 1 }.freeze

  lambda do |count|
    xs = count == xs0.length ? xs0 : xs0[0, count]
    ys = count == ys0.length ? ys0 : ys0[0, count]
    zipped = xs.zip(ys)
    left = zipped.map { |p| p[0] }
    right = zipped.map { |p| p[1] }
    _weighted_checksum(left) + _weighted_checksum(right)
  end
end
