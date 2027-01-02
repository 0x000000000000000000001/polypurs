# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

QueryState = Data.define(:i, :hits)
StepResult = Data.define(:done, :value)

def _h1(x)
  ((x * 26543 + 17) ^ ((x & 0xFFFFFFFF) >> 4)) & 16383
end

def _h2(x)
  ((x * 15973 + 97) ^ ((x & 0xFFFFFFFF) >> 6)) & 16383
end

def _h3(x)
  ((x * 31337 + 53) ^ ((x & 0xFFFFFFFF) >> 3)) & 16383
end

def _set_bit(pos, words)
  w_idx = (pos & 0xFFFFFFFF) >> 4
  mask = 1 << (pos & 15)
  words[w_idx] |= mask
end

def _get_bit(pos, words)
  w_idx = (pos & 0xFFFFFFFF) >> 4
  mask = 1 << (pos & 15)
  (words[w_idx] & mask) != 0
end

def _query_step(limit, words, st)
  i = st.i
  hits = st.hits
  return StepResult.new(true, hits) if i >= limit

  b1 = _get_bit(_h1(i), words)
  b2 = b1 ? _get_bit(_h2(i), words) : false
  b3 = b2 ? _get_bit(_h3(i), words) : false
  StepResult.new(false, QueryState.new(i + 1, b3 ? hits + 1 : hits))
end

def _run_bloom(n)
  words = Array.new(1024, 0)
  (0...n).each do |i|
    key = i * 2
    _set_bit(_h1(key), words)
    _set_bit(_h2(key), words)
    _set_bit(_h3(key), words)
  end
  limit = n * 2
  st = QueryState.new(0, 0)
  loop do
    res = _query_step(limit, words, st)
    return ((res.value + 0x80000000) & 0xFFFFFFFF) - 0x80000000 if res.done

    st = res.value
  end
end

def makeAction(_size)
  ->(count) { _run_bloom(count) }
end
