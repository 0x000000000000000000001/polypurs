# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  pairs = Array.new(size) { |i| ["k#{i}", i + 1].freeze }.freeze

  ->(count) do
    xs = count == pairs.length ? pairs : pairs[0, count]
    obj = xs.to_h.freeze
    vals = obj.values.freeze
    vals.reduce(vals.length) { |acc, v| acc + v }
  end
end
