# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  lambda do |count|
    st = 1
    ref = 7
    mul = 1103515245
    bias = 12345
    mask = 1048575
    i = 0
    while i < count
      st = (st * mul + bias + i) & mask
      ref = (ref + st) & mask if (i & 3) == 0
      i += 1
    end
    (st + ref) & mask
  end
end
