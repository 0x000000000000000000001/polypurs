# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (value, idx)| total + (1 + (idx % 2)) * value }
end

def makeAction(_size)
  lambda do |count|
    arr = []
    push = ->(v) { -> { arr << v } }
    (1..count).each { |i| push.call(i).call }
    _weighted_checksum(arr)
  end
end
