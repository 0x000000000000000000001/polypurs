# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (v, i)| total + (1 + (i % 2)) * v }
end

def _unfoldr(f, seed)
  out = []
  s = seed
  loop do
    step = f.call(s)
    return out.freeze if step.nil?

    out << step[0]
    s = step[1]
  end
end

def makeAction(_size)
  lambda do |count|
    arr = _unfoldr(->(i) { i > count ? nil : [i, i + 1] }, 1)
    _weighted_checksum(arr)
  end
end
