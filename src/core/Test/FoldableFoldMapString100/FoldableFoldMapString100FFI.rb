# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _checksum(s)
  s.each_char.reduce(0) { |t, c| t + c.ord }
end

def makeAction(size)
  data = (1..size).to_a.freeze

  ->(count) do
    xs = count == data.length ? data : data[0, count]
    _checksum(xs.reduce("") { |acc, x| "#{acc}#{x}," })
  end
end
