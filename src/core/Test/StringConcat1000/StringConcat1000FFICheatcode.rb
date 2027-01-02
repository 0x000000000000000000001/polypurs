# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = Array.new(size, "ab")

  ->(count) do
    selected = count == fixture.length ? fixture : fixture[0, count]
    result = selected.join
    total = 0
    result.each_codepoint { |cp| total += cp }
    total
  end
end
