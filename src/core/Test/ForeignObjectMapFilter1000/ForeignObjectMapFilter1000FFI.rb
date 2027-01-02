# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  obj = (0...size).each_with_object({}) { |i, h| h["k#{i}"] = i + 1 }.freeze

  ->(_count) do
    mapped = obj.transform_values { |v| v * 3 + 1 }.freeze
    filtered = mapped.select { |_k, v| (v % 2) == 0 }.freeze
    vals = filtered.values.freeze
    vals.reduce(vals.length) { |acc, v| acc + v }
  end
end
