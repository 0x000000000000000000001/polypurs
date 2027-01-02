# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

RecordLarge = Data.define(:a, :b, :c, :d, :e, :f, :g, :h, :i, :j, :k, :l, :m, :n, :o, :p)

def _sum_record(v)
  v.a + v.b + v.c + v.d + v.e + v.f + v.g + v.h +
    v.i + v.j + v.k + v.l + v.m + v.n + v.o + v.p
end

def makeAction(_size)
  inp = RecordLarge.new(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16)
  ->(count) do
    result = (0...count).reduce(inp) { |r, _| r.with(p: r.p + 1) }
    _sum_record(result) + _sum_record(inp)
  end
end
