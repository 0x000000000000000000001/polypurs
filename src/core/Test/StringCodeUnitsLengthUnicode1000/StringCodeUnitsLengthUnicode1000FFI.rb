# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _code_unit_length(value)
  value.each_char.reduce(0) { |acc, ch| acc + (ch.ord > 0xFFFF ? 2 : 1) }
end

def makeAction(size)
  unit = "a😀é"
  unit_len = unit.length
  fixture = (unit * size).freeze

  ->(count) do
    text = count == size ? fixture : fixture[0, count * unit_len]
    _code_unit_length(text)
  end
end
