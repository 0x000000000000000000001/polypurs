# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) {
    acc = 0.0
    i = 0
    while i < count
      x = i * 0.001 + 1.0
      acc += Math.sqrt(Math.sin(x).abs + Math.cos(x).abs + 1.0)
      i += 1
    end
    (acc * 100.0).floor
  }
end
