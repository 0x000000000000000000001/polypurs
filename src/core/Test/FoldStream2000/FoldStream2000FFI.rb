# frozen_string_literal: true

# FP-style native Ruby implementation (composed CPS streams and existential fold);
# preparation is outside the timed action.

MOD = 1_000_003

Weight = Data.define(:idx, :acc)
MinMax = Data.define(:empty, :lo, :hi)
CombinedState = Data.define(:sum, :count, :w, :mm)

COMBINED_INIT = CombinedState.new(0, 0, Weight.new(0, 0), MinMax.new(true, 0, 0))

def _stream_range(start, stop)
  ->(yield_fn) do
    (start...stop).each { |i| yield_fn.call(i) }
  end
end

def _stream_map(s, f)
  ->(yield_fn) do
    s.call(->(a) { yield_fn.call(f.call(a)) })
  end
end

def _stream_filter(s, pred)
  ->(yield_fn) do
    s.call(->(a) { yield_fn.call(a) if pred.call(a) })
  end
end

def _stream_map_maybe(s, f)
  ->(yield_fn) do
    s.call(->(a) do
      b = f.call(a)
      yield_fn.call(b) unless b.nil?
    end)
  end
end

def _mk_fold(step, init, extract)
  ->(s) do
    st = init
    s.call(->(a) { st = step.call(st, a) })
    extract.call(st)
  end
end

def _combined_step(st, a)
  w = st.w
  mm = st.mm
  next_mm = if mm.empty
              MinMax.new(false, a, a)
            else
              MinMax.new(false, a < mm.lo ? a : mm.lo, a > mm.hi ? a : mm.hi)
            end
  CombinedState.new(
    (st.sum + a) % MOD,
    st.count + 1,
    Weight.new(w.idx + 1, (w.acc + a * ((w.idx % 17) + 1)) % MOD),
    next_mm
  )
end

def _combined_extract(st)
  (st.sum + st.count * 17 + st.w.acc * 3 + (st.mm.hi - st.mm.lo)) % MOD
end

def makeAction(_size)
  combined = _mk_fold(
    ->(st, a) { _combined_step(st, a) },
    COMBINED_INIT,
    ->(st) { _combined_extract(st) }
  )

  ->(length) do
    (0...40).reduce(0) do |acc, _r|
      seed = acc
      s = _stream_map_maybe(
        _stream_filter(
          _stream_map(_stream_range(0, length), ->(k) { (k * 13 + seed + 7) % 1009 }),
          ->(v) { (v % 3) != 0 }
        ),
        ->(v) { (v % 7) == 0 ? nil : (v * 5 + 11) % 10007 }
      )
      (acc + combined.call(s)) % MOD
    end
  end
end
