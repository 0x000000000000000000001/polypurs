# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |t, (v, i)| t + (1 + (i % 2)) * v }
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  inp = Array.new(n0) { |i| i + 1 }.freeze

  ->(count) do
    n = count > 0 ? count : 0
    arr = inp[0, n]
    peek = ->(i) { -> { (i >= 0 && i < arr.length) ? arr[i] : nil } }
    poke = ->(i, v) { -> { arr[i] = v if i >= 0 && i < arr.length } }
    n.times do |i|
      v = peek.call(i).call
      poke.call(i, v + 1).call unless v.nil?
    end
    _weighted_checksum(arr)
  end
end
