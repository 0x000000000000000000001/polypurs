# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _to_code_point_array(value)
  value.each_char.map(&:ord).freeze
end

def makeAction(size)
  unit = "a😀é"
  unit_len = unit.length
  fixture = (unit * size).freeze

  ->(count) do
    text = count == size ? fixture : fixture[0, count * unit_len]
    _to_code_point_array(text).length
  end
end
