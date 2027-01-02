# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Ref = Struct.new(:value)

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |t, (v, i)| t + (1 + (i % 2)) * v }
end

def makeAction(size)
  data = (1..size).to_a.freeze

  ->(count) do
    xs = count == data.length ? data : data[0, count]
    ref = Ref.new(0)
    prefix = xs.map do |x|
      ref.value += x
      ref.value
    end.freeze
    _weighted_checksum(prefix)
  end
end
