# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Either = Data.define(:ok, :val)

def _traverse_either(arr, limit)
  out = []
  arr.each do |x|
    return Either.new(false, "overflow") if x > limit

    out << (x * 3 + 1)
  end
  Either.new(true, out.freeze)
end

def makeAction(size)
  xs = (1..size).to_a.freeze

  ->(count) do
    cur = count == xs.length ? xs : xs[0, count]
    r1 = _traverse_either(cur, 2000)
    s1 = r1.ok ? r1.val.reduce(0) { |a, b| (a + b) % 1_000_003 } : -1
    r2 = _traverse_either(cur, 950)
    s2 = r2.ok ? r2.val.length : 77
    s1 + s2
  end
end
