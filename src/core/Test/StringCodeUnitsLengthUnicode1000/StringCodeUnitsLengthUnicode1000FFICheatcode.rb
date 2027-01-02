# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  unit = "a😀é"
  unit_len = unit.length
  fixture = unit * size

  ->(count) do
    text = count == size ? fixture : fixture[0, count * unit_len]
    text.encode(Encoding::UTF_16LE).bytesize >> 1
  end
end
