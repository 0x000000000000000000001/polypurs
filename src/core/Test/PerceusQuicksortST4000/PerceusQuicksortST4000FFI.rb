# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

FpStep = Data.define(:done, :next_state, :res)
FpPartState = Data.define(:i, :j)
FpFillState = Data.define(:i, :seed)

def _tail_rec(f, init)
  s = init
  loop do
    st = f.call(s)
    return st.res if st.done

    s = st.next_state
  end
end

def _peek_or(idx, arr)
  idx >= 0 && idx < arr.length ? arr[idx] : 0
end

def _poke(idx, val, arr)
  arr[idx] = val if idx >= 0 && idx < arr.length
end

def _swap_at(i, j, arr)
  vi = _peek_or(i, arr)
  vj = _peek_or(j, arr)
  _poke(i, vj, arr)
  _poke(j, vi, arr)
end

def _partition(arr, lo, hi)
  mid = (lo + hi) >> 1
  _swap_at(mid, hi, arr)
  pivot = _peek_or(hi, arr)

  step = ->(st) {
    if st.j >= hi
      _swap_at(st.i, hi, arr)
      return FpStep.new(true, nil, st.i)
    end
    vj = _peek_or(st.j, arr)
    if vj <= pivot
      _swap_at(st.i, st.j, arr)
      FpStep.new(false, FpPartState.new(st.i + 1, st.j + 1), 0)
    else
      FpStep.new(false, FpPartState.new(st.i, st.j + 1), 0)
    end
  }

  _tail_rec(step, FpPartState.new(lo, lo))
end

def _qsort(arr, lo, hi)
  return if lo >= hi

  p = _partition(arr, lo, hi)
  _qsort(arr, lo, p - 1)
  _qsort(arr, p + 1, hi)
end

def _checksum(xs, n)
  step = ->(st) {
    return FpStep.new(true, nil, st.seed) if st.i >= n

    v = _peek_or(st.i, xs)
    FpStep.new(false, FpFillState.new(st.i + 1, (st.seed * 31 + v + st.i) % 1000003), 0)
  }

  _tail_rec(step, FpFillState.new(0, 0))
end

def makeAction(size)
  raw_input = []
  fill_step = ->(st) {
    return FpStep.new(true, nil, 0) if st.i >= size

    nxt = (st.seed * 11035 + 12345) % 65521
    raw_input << nxt
    FpStep.new(false, FpFillState.new(st.i + 1, nxt), 0)
  }
  _tail_rec(fill_step, FpFillState.new(0, 12345))
  input_data = raw_input.freeze

  ->(count) {
    arr = input_data.take(count > 0 ? count : 0)
    _qsort(arr, 0, count - 1) if count > 1
    _checksum(arr, count)
  }
end
