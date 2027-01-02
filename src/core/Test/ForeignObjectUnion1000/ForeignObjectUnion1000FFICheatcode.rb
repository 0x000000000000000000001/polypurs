# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  half = size >> 1
  left = {}
  right = {}
  idx = 0
  while idx < size
    left["k#{idx}"] = idx + 1
    right["k#{idx + half}"] = idx + 10_001
    idx += 1
  end

  ->(_count) do
    merged = {}
    right.each { |k, v| merged[k] = v }
    left.each { |k, v| merged[k] = v }
    total = 0
    sz = 0
    merged.each_value do |v|
      total += v
      sz += 1
    end
    total + sz
  end
end
