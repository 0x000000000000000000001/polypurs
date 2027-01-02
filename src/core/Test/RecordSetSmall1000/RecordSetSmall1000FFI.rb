# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

RecordSmall = Data.define(:a, :b)

def _sum_record(v)
  v.a + v.b
end

def makeAction(_size)
  inp = RecordSmall.new(1, 2)
  ->(count) do
    result = (0...count).reduce(inp) { |r, _| r.with(b: r.b + 1) }
    _sum_record(result) + _sum_record(inp)
  end
end
