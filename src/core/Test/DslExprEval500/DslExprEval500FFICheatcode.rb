# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

class ImpParser
  def initialize
    @s = ""
    @length = 0
    @pos = 0
    @env_names = []
    @env_vals = []
  end

  def reset(src)
    @s = src
    @length = src.bytesize
    @pos = 0
    @env_names.clear
    @env_vals.clear
  end

  def skip_ws
    s = @s
    length = @length
    p = @pos
    p += 1 while p < length && s.getbyte(p) == 32
    @pos = p
  end

  def atom
    skip_ws
    p = @pos
    length = @length
    return 0 if p >= length

    s = @s
    b = s.getbyte(p)
    if b == 40
      @pos = p + 1
      v = expr
      skip_ws
      @pos += 1
      return v
    end
    if b >= 48 && b <= 57
      v = 0
      while p < length
        c = s.getbyte(p)
        break unless c >= 48 && c <= 57

        v = v * 10 + (c - 48)
        p += 1
      end
      @pos = p
      return v
    end
    start = p
    while p < length
      c = s.getbyte(p)
      break unless (c >= 97 && c <= 122) || (c >= 48 && c <= 57)

      p += 1
    end
    @pos = p
    nm = s.byteslice(start, p - start)
    names = @env_names
    idx = names.length - 1
    while idx >= 0
      return @env_vals[idx] if names[idx] == nm

      idx -= 1
    end
    0
  end

  def mul
    lhs = atom
    loop do
      skip_ws
      if @pos < @length && @s.getbyte(@pos) == 42
        @pos += 1
        lhs = (lhs * atom) % MOD
      else
        break
      end
    end
    lhs
  end

  def add
    lhs = mul
    loop do
      skip_ws
      if @pos < @length
        ch = @s.getbyte(@pos)
        if ch == 43
          @pos += 1
          lhs = (lhs + mul) % MOD
          next
        end
        if ch == 45
          @pos += 1
          lhs = (lhs - mul) % MOD
          next
        end
      end
      break
    end
    lhs
  end

  def expr
    skip_ws
    p = @pos
    s = @s
    length = @length
    if p + 4 <= length && s.getbyte(p) == 108 && s.getbyte(p + 1) == 101 && s.getbyte(p + 2) == 116 && s.getbyte(p + 3) == 32
      p += 4
      p += 1 while p < length && s.getbyte(p) == 32
      start = p
      while p < length
        c = s.getbyte(p)
        break unless (c >= 97 && c <= 122) || (c >= 48 && c <= 57)

        p += 1
      end
      nm = s.byteslice(start, p - start)
      p += 1 while p < length && s.getbyte(p) == 32
      @pos = p + 1 # '='
      rhs = expr
      skip_ws
      @pos += 3 # 'in '
      @env_names << nm
      @env_vals << rhs
      body = expr
      @env_names.pop
      @env_vals.pop
      return body
    end
    if p + 3 <= length && s.getbyte(p) == 105 && s.getbyte(p + 1) == 102 && s.getbyte(p + 2) == 32
      @pos = p + 3
      cond = expr
      skip_ws
      @pos += 1 # '?'
      tbr = expr
      skip_ws
      @pos += 1 # ':'
      fbr = expr
      return cond > 0 ? tbr : fbr
    end
    add
  end
end

def makeAction(size)
  progs = Array.new(size) do |i|
    a = ((i * 7 + 3) % 41) + 1
    b = ((i * 11 + 5) % 29) + 1
    c = ((i * 13 + 2) % 19) + 1
    "let x = #{a} * #{b} + #{c} in let y = x - #{b} * 3 in if y ? (x + y) * #{c} : x * 2 + #{a}".freeze
  end.freeze
  parser = ImpParser.new

  ->(count) do
    total = 0
    i = 0
    while i < count
      parser.reset(progs[i])
      total = (total * 31 + parser.expr) % MOD
      i += 1
    end
    total
  end
end
