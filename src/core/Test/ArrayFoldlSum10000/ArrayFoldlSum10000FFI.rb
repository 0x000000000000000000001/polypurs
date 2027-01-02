# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inp = Array.new(size) { |i| i + 1 }.freeze

  lambda do |count|
    xs = count == inp.length ? inp : inp[0, count]
    xs.reduce(0) { |total, value| total + value }
  end
end
