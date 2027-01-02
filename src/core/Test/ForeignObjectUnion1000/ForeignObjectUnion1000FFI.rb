# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  half = size >> 1
  left = (0...size).each_with_object({}) { |i, h| h["k#{i}"] = i + 1 }.freeze
  right = (0...size).each_with_object({}) { |i, h| h["k#{i + half}"] = i + 10_001 }.freeze

  ->(_count) do
    merged = right.merge(left).freeze
    vals = merged.values.freeze
    vals.reduce(vals.length) { |acc, v| acc + v }
  end
end
