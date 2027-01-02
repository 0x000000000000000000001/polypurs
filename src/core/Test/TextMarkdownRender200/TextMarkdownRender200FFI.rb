# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Inline = Data.define(:tag, :s)
Block = Data.define(:tag, :xs, :lvl)

def _find_char(s, ch, i, n)
  while i < n
    return i if s[i] == ch
    i += 1
  end
  n
end

def _parse_inlines(s)
  n = s.length
  acc = []
  buf = []
  i = 0
  while i < n
    c = s[i]
    if c == "`"
      end_idx = _find_char(s, "`", i + 1, n)
      unless buf.empty?
        acc << Inline.new(0, buf.join)
        buf = []
      end
      acc << Inline.new(1, s[i + 1, end_idx - i - 1])
      i = end_idx + 1
    elsif c == "*" && i + 1 < n && s[i + 1] == "*"
      end_idx = _find_char(s, "*", i + 2, n)
      unless buf.empty?
        acc << Inline.new(0, buf.join)
        buf = []
      end
      acc << Inline.new(2, s[i + 2, end_idx - i - 2])
      i = end_idx + 2
    else
      buf << c
      i += 1
    end
  end
  acc << Inline.new(0, buf.join) unless buf.empty?
  acc.freeze
end

def _parse_line(line)
  ln = line.length
  if ln >= 3 && line.start_with?("###")
    Block.new(0, _parse_inlines(ln > 4 ? line[4..] : ""), 3)
  elsif ln >= 2 && line.start_with?("##")
    Block.new(0, _parse_inlines(ln > 3 ? line[3..] : ""), 2)
  elsif ln >= 1 && line[0] == "#"
    Block.new(0, _parse_inlines(ln > 2 ? line[2..] : ""), 1)
  elsif ln >= 2 && line.start_with?("- ")
    Block.new(1, _parse_inlines(line[2..]), 0)
  else
    Block.new(2, _parse_inlines(line), 0)
  end
end

def _render_inline(node)
  if node.tag == 0
    node.s
  elsif node.tag == 1
    "<code>#{node.s}</code>"
  else
    "<strong>#{node.s}</strong>"
  end
end

def _render_block(block)
  inner = block.xs.map { |node| _render_inline(node) }.join
  if block.tag == 0
    tag = "h#{block.lvl}"
    "<#{tag}>#{inner}</#{tag}>"
  elsif block.tag == 1
    "<li>#{inner}</li>"
  else
    "<p>#{inner}</p>"
  end
end

def _hash_str(s)
  s.each_codepoint.reduce(0) { |acc, cp| (acc * 31 + cp) % 1000003 }
end

def _mk_line(i)
  m = i % 5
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
end

def makeAction(size)
  doc = Array.new(size) { |i| _mk_line(i) }.join("\n").freeze

  lambda do |_count|
    html = doc.split("\n", -1).map { |line| _render_block(_parse_line(line)) }.join("\n")
    (html.length * 13 + _hash_str(html)) % 1000003
  end
end
