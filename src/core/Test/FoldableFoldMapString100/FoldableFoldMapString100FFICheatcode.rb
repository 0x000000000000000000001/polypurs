# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  data = Array.new(size) { |i| i + 1 }

  ->(count) do
    out = String.new
    i = 0
    while i < count
      out << data[i].to_s << ","
      i += 1
    end
    total = 0
    i = 0
    len = out.bytesize
    while i < len
      total += out.getbyte(i)
      i += 1
    end
    total
  end
end
