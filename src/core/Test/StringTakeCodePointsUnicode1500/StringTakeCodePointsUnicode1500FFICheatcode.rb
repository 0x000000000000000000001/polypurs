# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  unit = "a😀é"
  unit_len = unit.length
  fixture = (unit * size).freeze

  ->(count) do
    text = count == size ? fixture : fixture[0, count * unit_len]
    take = count + (count / 2)
    result = text[0, take]
    total = 0
    result.each_codepoint { |cp| total += cp }
    total
  end
end
