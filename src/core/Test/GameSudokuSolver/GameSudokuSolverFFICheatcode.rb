# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

ALL_PUZZLES = [
  [
    5, 3, 0, 0, 7, 0, 0, 0, 0,
    6, 0, 0, 1, 9, 5, 0, 0, 0,
    0, 9, 8, 0, 0, 0, 0, 6, 0,
    8, 0, 0, 0, 6, 0, 0, 0, 3,
    4, 0, 0, 8, 0, 3, 0, 0, 1,
    7, 0, 0, 0, 2, 0, 0, 0, 6,
    0, 6, 0, 0, 0, 0, 2, 8, 0,
    0, 0, 0, 4, 1, 9, 0, 0, 5,
    0, 0, 0, 0, 8, 0, 0, 7, 9
  ].freeze,
  [
    0, 0, 0, 2, 6, 0, 7, 0, 1,
    6, 8, 0, 0, 7, 0, 0, 9, 0,
    1, 9, 0, 0, 0, 4, 5, 0, 0,
    8, 2, 0, 1, 0, 0, 0, 4, 0,
    0, 0, 4, 6, 0, 2, 9, 0, 0,
    0, 5, 0, 0, 0, 3, 0, 2, 8,
    0, 0, 9, 3, 0, 0, 0, 7, 4,
    0, 4, 0, 0, 5, 0, 0, 3, 6,
    7, 0, 3, 0, 1, 8, 0, 0, 0
  ].freeze,
  [
    0, 2, 0, 6, 0, 8, 0, 0, 0,
    5, 8, 0, 0, 0, 9, 7, 0, 0,
    0, 0, 0, 0, 4, 0, 0, 0, 0,
    3, 7, 0, 0, 0, 0, 5, 0, 0,
    6, 0, 0, 0, 0, 0, 0, 0, 4,
    0, 0, 8, 0, 0, 0, 0, 1, 3,
    0, 0, 0, 0, 2, 0, 0, 0, 0,
    0, 0, 9, 8, 0, 0, 0, 3, 6,
    0, 0, 0, 3, 0, 6, 0, 9, 0
  ].freeze
].freeze

class ImpSudoku
  attr_reader :bd

  def initialize(puzzle)
    @bd = puzzle.dup
    rows = Array.new(9, 0)
    cols = Array.new(9, 0)
    boxes = Array.new(9, 0)
    emp = Array.new(81, 0)
    nemp = 0
    i = 0
    while i < 81
      v = puzzle[i]
      if v == 0
        emp[nemp] = i
        nemp += 1
      else
        r = i / 9
        c = i % 9
        b = (r / 3) * 3 + (c / 3)
        bit = 1 << v
        rows[r] |= bit
        cols[c] |= bit
        boxes[b] |= bit
      end
      i += 1
    end
    @rows = rows
    @cols = cols
    @boxes = boxes
    @emp = emp
    @nemp = nemp
  end

  def bt(pos)
    return true if pos >= @nemp

    cell = @emp[pos]
    r = cell / 9
    c = cell % 9
    b = (r / 3) * 3 + (c / 3)
    rows = @rows
    cols = @cols
    boxes = @boxes
    bd = @bd
    used = rows[r] | cols[c] | boxes[b]
    d = 1
    while d <= 9
      bit = 1 << d
      if (used & bit) == 0
        bd[cell] = d
        rows[r] |= bit
        cols[c] |= bit
        boxes[b] |= bit
        return true if bt(pos + 1)

        bd[cell] = 0
        rows[r] &= ~bit
        cols[c] &= ~bit
        boxes[b] &= ~bit
      end
      d += 1
    end
    false
  end
end

def makeAction(size)
  k0 = size < 0 ? 0 : (size > ALL_PUZZLES.length ? ALL_PUZZLES.length : size.to_i)
  puzzles = ALL_PUZZLES[0, k0]

  ->(count) do
    k = count < 0 ? 0 : (count > k0 ? k0 : count.to_i)
    acc = 0
    p_idx = 0
    while p_idx < k
      solver = ImpSudoku.new(puzzles[p_idx])
      solver.bt(0)
      bd = solver.bd
      sc = 0
      i = 0
      while i < 81
        sc = (sc * 11 + bd[i]) % 1_000_003
        i += 1
      end
      acc = (acc * 31 + sc) % 1_000_003
      p_idx += 1
    end
    acc
  end
end
