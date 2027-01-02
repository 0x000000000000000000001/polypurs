# frozen_string_literal: true

# Imperative native Ruby implementation (in-place mutable nested records).

class Inner
  attr_accessor :e, :f

  def initialize(e, f)
    @e = e
    @f = f
  end
end

class Mid
  attr_accessor :c, :d

  def initialize(c, d)
    @c = c
    @d = d
  end
end

class Outer
  attr_accessor :a, :b

  def initialize(a, b)
    @a = a
    @b = b
  end
end

def runRecordsFFICheatcode(limit)
  n = limit.to_i
  r = Outer.new(0, Mid.new(0, Inner.new(0, 0)))
  while n > 0
    r.a += 1
    r.b.c += 2
    r.b.d.e += 3
    r.b.d.f += n % 5
    n -= 1
  end
  r.b.d.f
end
