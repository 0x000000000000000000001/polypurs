# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  lines = Array.new(size)
  i = 0
  while i < size
    m = i % 5
    lines[i] =
      if m == 0
        "# Section #{i} with `code_#{i}`"
      elsif m == 1
        "## Sub **bold#{i}** item"
      elsif m == 2
        "- bullet `k#{i}` and **val#{i}**"
      elsif m == 3
        "### Note #{i}"
      else
        "Plain text line #{i} with `inline` and **emphasis** end."
      end
    i += 1
  end
  doc = lines.join("\n").freeze
  dlen = doc.bytesize

  lambda do |_count|
    out = String.new(capacity: dlen * 2)
    p_idx = 0
    first = true
    while p_idx < dlen
      nl = doc.index("\n", p_idx) || dlen
      out << "\n" unless first
      first = false
      llen = nl - p_idx
      close = "</p>"
      start = p_idx
      b0 = doc.getbyte(p_idx)
      if llen >= 3 && b0 == 35 && doc.getbyte(p_idx + 1) == 35 && doc.getbyte(p_idx + 2) == 35
        out << "<h3>"
        close = "</h3>"
        start = p_idx + 4
      elsif llen >= 2 && b0 == 35 && doc.getbyte(p_idx + 1) == 35
        out << "<h2>"
        close = "</h2>"
        start = p_idx + 3
      elsif llen >= 1 && b0 == 35
        out << "<h1>"
        close = "</h1>"
        start = p_idx + 2
      elsif llen >= 2 && b0 == 45 && doc.getbyte(p_idx + 1) == 32
        out << "<li>"
        close = "</li>"
        start = p_idx + 2
      else
        out << "<p>"
      end

      pos = start
      lit_start = start
      while pos < nl
        ch = doc.getbyte(pos)
        if ch == 96
          out << doc.byteslice(lit_start, pos - lit_start) if pos > lit_start
          e = doc.index("`", pos + 1)
          e = nl if e.nil? || e > nl
          out << "<code>"
          out << doc.byteslice(pos + 1, e - pos - 1) if e > pos + 1
          out << "</code>"
          pos = e + 1
          lit_start = pos
        elsif ch == 42 && pos + 1 < nl && doc.getbyte(pos + 1) == 42
          out << doc.byteslice(lit_start, pos - lit_start) if pos > lit_start
          e = doc.index("*", pos + 2)
          e = nl if e.nil? || e > nl
          out << "<strong>"
          out << doc.byteslice(pos + 2, e - pos - 2) if e > pos + 2
          out << "</strong>"
          pos = e + 2
          lit_start = pos
        else
          pos += 1
        end
      end
      out << doc.byteslice(lit_start, nl - lit_start) if lit_start < nl
      out << close
      p_idx = nl + 1
    end

    h = 0
    olen = out.bytesize
    k = 0
    while k < olen
      h = (h * 31 + out.getbyte(k)) % 1000003
      k += 1
    end
    (olen * 13 + h) % 1000003
  end
end
