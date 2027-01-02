# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _checksum(text)
  text.each_char.reduce(0) { |total, ch| total + ch.ord }
end

def makeAction(size)
  fixture = Array.new(size, "ab").freeze

  ->(count) do
    selected = count == fixture.length ? fixture : fixture[0, count]
    joined = selected.reduce("") { |text, part| text + part }
    _checksum(joined)
  end
end
