# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = Array.new(size, "abc").join(",").freeze

  ->(count) do
    text = count == size ? fixture : (count > 0 ? fixture[0, count * 4 - 1] : "")
    parts = text.empty? ? [""] : text.split(",", -1)
    n_parts = parts.length
    total = n_parts
    i = 0
    while i < n_parts
      part = parts[i]
      j = 0
      plen = part.bytesize
      while j < plen
        total += part.getbyte(j)
        j += 1
      end
      i += 1
    end
    total
  end
end
