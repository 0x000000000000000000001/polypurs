# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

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

CELL_INDICES = (0...81).to_a.freeze
ZEROS_9 = Array.new(9, 0).freeze

SudokuState = Data.define(:board, :rows, :cols, :boxes)

def _place(st, cell, r, c, b, d, bit)
  board = st.board.dup
  board[cell] = d
  rows = st.rows.dup
  rows[r] |= bit
  cols = st.cols.dup
  cols[c] |= bit
  boxes = st.boxes.dup
  boxes[b] |= bit
  SudokuState.new(board: board.freeze, rows: rows.freeze, cols: cols.freeze, boxes: boxes.freeze)
end

def _try_digit(d, cell, r, c, b, used, pos, num_empty, empties, st)
  return nil if d > 9

  bit = 1 << d
  if (used & bit) != 0
    return _try_digit(d + 1, cell, r, c, b, used, pos, num_empty, empties, st)
  end

  solved = _backtrack(pos + 1, num_empty, empties, _place(st, cell, r, c, b, d, bit))
  return solved unless solved.nil?

  _try_digit(d + 1, cell, r, c, b, used, pos, num_empty, empties, st)
end

def _backtrack(pos, num_empty, empties, st)
  return st.board if pos >= num_empty

  cell = empties[pos]
  r = cell / 9
  c = cell % 9
  b = (r / 3) * 3 + (c / 3)
  used = st.rows[r] | st.cols[c] | st.boxes[b]
  _try_digit(1, cell, r, c, b, used, pos, num_empty, empties, st)
end

def _solve_sudoku(puzzle)
  init_state = SudokuState.new(board: puzzle, rows: ZEROS_9, cols: ZEROS_9, boxes: ZEROS_9)
  st, empties = CELL_INDICES.reduce([init_state, [].freeze]) do |(cur_st, cur_empties), idx|
    v = puzzle[idx]
    if v == 0
      [cur_st, (cur_empties + [idx]).freeze]
    else
      r = idx / 9
      c = idx % 9
      b = (r / 3) * 3 + (c / 3)
      [_place(cur_st, idx, r, c, b, v, 1 << v), cur_empties]
    end
  end
  solved = _backtrack(0, empties.length, empties, st)
  board = solved.nil? ? puzzle : solved
  board.reduce(0) { |total, v| (total * 11 + v) % 1_000_003 }
end

def makeAction(size)
  k0 = size < 0 ? 0 : (size > ALL_PUZZLES.length ? ALL_PUZZLES.length : size.to_i)
  puzzles = ALL_PUZZLES[0, k0].freeze

  ->(count) do
    total = puzzles.length
    k = count < 0 ? 0 : (count > total ? total : count.to_i)
    cur = k == total ? puzzles : puzzles[0, k]
    cur.reduce(0) { |acc, puzzle| (acc * 31 + _solve_sudoku(puzzle)) % 1_000_003 }
  end
end
