# frozen_string_literal: true

# Imperative native Ruby implementation (class method dispatch).

class Monoidish
  def mempty_
    1
  end

  def mappend_(x, y)
    x + y
  end
end

def runPolymorphismFFICheatcode(limit)
  n = limit.to_i
  acc = 0
  m = Monoidish.new
  while n > 0
    acc = m.mappend_(acc, m.mempty_)
    n -= 1
  end
  acc
end
