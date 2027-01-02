# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = ("a" * size) + "needle"

  ->(count) do
    text = count == size ? fixture : fixture[0, count] + "needle"
    text.index("needle") || -1
  end
end
