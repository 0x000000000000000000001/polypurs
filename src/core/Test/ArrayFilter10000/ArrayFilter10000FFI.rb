# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (value, idx)| total + (1 + (idx % 2)) * value }
end

def makeAction(size)
  inp = Array.new(size) { |i| i + 1 }.freeze

  lambda do |count|
    xs = count == inp.length ? inp : inp[0, count]
    _weighted_checksum(xs.select { |v| (v % 2) == 0 })
  end
end
