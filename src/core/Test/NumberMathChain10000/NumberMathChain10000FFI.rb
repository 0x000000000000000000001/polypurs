# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _step(acc, i)
  x = i * 0.001 + 1.0
  acc + Math.sqrt(Math.sin(x).abs + Math.cos(x).abs + 1.0)
end

def makeAction(_size)
  ->(count) {
    acc = (0...count).reduce(0.0) { |a, i| _step(a, i) }
    (acc * 100.0).floor
  }
end
