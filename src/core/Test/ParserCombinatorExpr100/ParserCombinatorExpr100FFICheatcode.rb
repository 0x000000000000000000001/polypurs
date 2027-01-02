# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class ExprParser
  def initialize
    @s = ""
    @n = 0
    @pos = 0
  end

  def parse(str)
    @s = str
    @n = str.bytesize
    @pos = 0
    parse_expr
  end

  def parse_atom
    if @s.getbyte(@pos) == 40
      @pos += 1
      v = parse_expr
      @pos += 1
      return v
    end
    v = 0
    while @pos < @n
      b = @s.getbyte(@pos)
      if b >= 48 && b <= 57
        v = v * 10 + (b - 48)
        @pos += 1
      else
        break
      end
    end
    v
  end

  def parse_term
    v = parse_atom
    while @pos < @n && @s.getbyte(@pos) == 42
      @pos += 1
      v *= parse_atom
    end
    v
  end

  def parse_expr
    v = parse_term
    while @pos < @n
      b = @s.getbyte(@pos)
      if b == 43
        @pos += 1
        v += parse_term
      elsif b == 45
        @pos += 1
        v -= parse_term
      else
        break
      end
    end
    v
  end
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  exprs = Array.new(n0)
  i = 0
  while i < n0
    a = (i * 7 + 3) % 40 + 1
    b = (i * 11 + 5) % 30 + 1
    c = (i * 13 + 2) % 15 + 1
    d = (i * 5 + 1) % 12 + 1
    exprs[i] = "(#{a}+#{b})*#{c}-(#{d}*#{c + 1}+#{a})+(#{b}+#{d})*3"
    i += 1
  end
  parser = ExprParser.new

  ->(count) {
    acc = 0
    j = 0
    while j < count
      acc = (acc + parser.parse(exprs[j])) % 1000003
      j += 1
    end
    acc
  }
end
