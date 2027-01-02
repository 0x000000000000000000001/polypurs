# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _mk_key(i)
  (i * 7919 + 104729) % 100003
end

def makeAction(size)
  keys = Array.new(size, 0)
  vals = Array.new(size, 0)
  queries = Array.new(size, 0)
  del_count = size >> 2
  deletes = Array.new(del_count, 0)
  i = 0
  while i < size
    k = _mk_key(i)
    keys[i] = k
    vals[i] = i + 1
    queries[i] = (i & 1) == 0 ? k : _mk_key(i + size)
    i += 1
  end
  i = 0
  while i < del_count
    deletes[i] = _mk_key(i * 4)
    i += 1
  end

  ->(_count) {
    m = {}
    idx = 0
    while idx < size
      m[keys[idx]] = vals[idx]
      idx += 1
    end
    lsum = 0
    idx = 0
    while idx < size
      v = m[queries[idx]]
      lsum += v if v
      idx += 1
    end
    idx = 0
    while idx < del_count
      m.delete(deletes[idx])
      idx += 1
    end
    rsum = 0
    m.each_value { |v| rsum += v }
    lsum + rsum + m.length
  }
end
