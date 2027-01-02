# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  left = Array.new(size) { |i| i + 1 }.freeze
  right = (size > 0 ? Array.new(size) { |i| i == size - 1 ? size + 1 : i + 1 } : []).freeze

  lambda do |count|
    l_slice = count == left.length ? left : left[0, count]
    r_slice = count == right.length ? right : right[0, count]
    l_slice.each_with_index.all? { |v, i| v == r_slice[i] } ? 1 : 0
  end
end
