# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

RecordMedium = Data.define(:a, :b, :c, :d, :e, :f, :g, :h)

def _sum_record(v)
  v.a + v.b + v.c + v.d + v.e + v.f + v.g + v.h
end

def makeAction(_size)
  inp = RecordMedium.new(1, 2, 3, 4, 5, 6, 7, 8)
  ->(count) do
    result = (0...count).reduce(inp) { |r, _| r.with(h: r.h + 1) }
    _sum_record(result) + _sum_record(inp)
  end
end
