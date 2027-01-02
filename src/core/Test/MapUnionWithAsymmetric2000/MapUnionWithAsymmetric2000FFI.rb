# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _make_delta(i)
  k1 = "sym_#{(i * 11 + 3) % 503}"
  v1 = (i % 17) + 1
  k2 = "sym_#{(i * 7 + 1) % 503}"
  v2 = (i % 13) + 1
  k1 == k2 ? [[k2, v2].freeze].freeze : [[k1, v1].freeze, [k2, v2].freeze].freeze
end

def _merge_delta(acc, delta)
  delta.each do |k, v|
    acc[k] = acc.fetch(k, 0) + v
  end
  acc
end

def makeAction(size)
  deltas = Array.new(size) { |i| _make_delta(i) }.freeze

  ->(count) {
    xs = count == deltas.length ? deltas : deltas[0, count]
    merged = xs.reduce({}) { |acc, delta| _merge_delta(acc, delta) }
    total = merged.each_value.reduce(0) { |acc, v| (acc + v) % 1000000007 }
    total + merged.length
  }
end
