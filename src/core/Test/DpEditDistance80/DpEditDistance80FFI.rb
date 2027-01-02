# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

RowState = Data.define(:left, :row)

def _mk_codes(seed, length)
  Array.new(length) { |i| 97 + ((i * seed + 7) % 13) }.freeze
end

def _next_row(i, ca, b, prev)
  init = RowState.new(i, [i].freeze)
  res = b.each_with_index.reduce(init) do |st, (cb, idx)|
    diag = prev[idx]
    left = st.left
    cost = if ca == cb
             diag
           else
             up = prev[idx + 1]
             mn = diag < up ? diag : up
             mn = left if left < mn
             1 + mn
           end
    RowState.new(cost, (st.row + [cost]).freeze)
  end
  res.row
end

def _edit_distance(a, b)
  n = b.length
  init_row = (0..n).to_a.freeze
  final_row = a.each_with_index.reduce(init_row) do |prev, (ca, idx)|
    _next_row(idx + 1, ca, b, prev)
  end
  n < final_row.length ? final_row[n] : 0
end

def makeAction(size)
  length = size > 0 ? size : 0
  a = _mk_codes(5, length)
  b = _mk_codes(9, length)
  c = _mk_codes(11, length)

  ->(count) {
    total = a.length
    k = count < 0 ? 0 : (count > total ? total : count)
    sa = k == total ? a : a[0, k]
    sb = k == total ? b : b[0, k]
    sc = k == total ? c : c[0, k]
    d1 = _edit_distance(sa, sb)
    d2 = _edit_distance(sb, sc)
    d3 = _edit_distance(sa, sc)
    d1 * 10_000 + d2 * 100 + d3
  }
end
