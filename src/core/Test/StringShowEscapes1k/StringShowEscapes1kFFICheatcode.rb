# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

require "json"

def makeAction(size)
  fixture = ("line\"a\\b\tc\n123456789" * size).freeze

  ->(_count) do
    out = JSON.generate(fixture)
    total = 0
    i = 0
    n = out.bytesize
    while i < n
      total += out.getbyte(i)
      i += 1
    end
    total
  end
end
