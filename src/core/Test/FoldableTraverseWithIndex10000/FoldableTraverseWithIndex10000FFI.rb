# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |t, (v, i)| t + (1 + (i % 2)) * v }
end

def _traverse_with_index_maybe(f, xs)
  out = []
  xs.each_with_index do |x, i|
    v = f.call(i, x)
    return nil if v.nil?

    out << v
  end
  out.freeze
end

def makeAction(size)
  data = (1..size).to_a.freeze
  step = ->(i, x) { x > 0 ? x + (i % 7) : nil }

  ->(count) do
    xs = count == data.length ? data : data[0, count]
    res = _traverse_with_index_maybe(step, xs)
    res.nil? ? -1 : _weighted_checksum(res)
  end
end
