# frozen_string_literal: true

# FP-style native Ruby implementation (immutable nested records).

Inner = Data.define(:e, :f)
Mid = Data.define(:c, :d)
Outer = Data.define(:a, :b)

def _step(r, n)
  Outer.new(
    r.a + 1,
    Mid.new(
      r.b.c + 2,
      Inner.new(r.b.d.e + 3, r.b.d.f + (n % 5))
    )
  )
end

def runRecordsFFI(limit)
  n = limit.to_i
  init = Outer.new(0, Mid.new(0, Inner.new(0, 0)))
  final = n.downto(1).reduce(init) { |r, i| _step(r, i) }
  final.b.d.f
end
