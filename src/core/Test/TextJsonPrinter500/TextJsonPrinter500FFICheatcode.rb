# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

ESC_MAP = { "\\" => "\\\\", "\"" => "\\\"", "\n" => "\\n" }.freeze
ESC_RE = /[\\"\n]/

def makeAction(size)
  names = Array.new(size) { |i| ((i % 7) == 0 ? "item_#{i}\\\"ok" : "item_#{i}").freeze }.freeze

  ->(count) do
    out = String.new(capacity: count * 72)
    out << "["
    i = 0
    while i < count
      out << "," if i > 0
      out << "{\"id\":"
      out << i.to_s
      out << ",\"name\":\""
      out << names[i].gsub(ESC_RE, ESC_MAP)
      out << "\",\"active\":"
      out << ((i & 1) == 0 ? "true" : "false")
      out << ",\"tags\":["
      out << (i % 5).to_s
      out << ","
      out << ((i * 3) % 11).to_s
      out << ","
      out << ((i & 3) == 0 ? "null" : "\"std\"")
      out << "]}"
      i += 1
    end
    out << "]"

    h = 0
    j = 0
    n = out.bytesize
    while j < n
      h = (h * 31 + out.getbyte(j)) % 1000003
      j += 1
    end
    (n * 17 + h) % 1000003
  end
end
