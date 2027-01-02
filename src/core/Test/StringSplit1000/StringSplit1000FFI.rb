# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _checksum(text)
  text.each_codepoint.reduce(0) { |total, cp| total + cp }
end

def makeAction(size)
  fixture = Array.new(size, "abc").join(",").freeze

  ->(count) do
    text = count == size ? fixture : (count > 0 ? fixture[0, count * 4 - 1] : "")
    parts = (text.empty? ? [""] : text.split(",", -1)).freeze
    parts.reduce(parts.length) { |total, part| total + _checksum(part) }
  end
end
