# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _checksum(text)
  text.each_codepoint.reduce(0) { |total, cp| total + cp }
end

def makeAction(size)
  unit = "a😀é"
  unit_len = unit.length
  fixture = (unit * size).freeze

  ->(count) do
    text = count == size ? fixture : fixture[0, count * unit_len]
    take = count + (count / 2)
    result = text.each_char.take(take).join
    _checksum(result)
  end
end
