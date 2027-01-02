# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _defer(fn)
  done = false
  val = 0
  -> {
    unless done
      val = fn.call
      done = true
    end
    val
  }
end

def _map_lazy(f, lazy)
  _defer(-> { f.call(lazy.call) })
end

def _bind_lazy(lazy, f)
  _defer(-> { f.call(lazy.call).call })
end

def _ap_lazy(lf, lx)
  _defer(-> { lf.call.call(lx.call) })
end

def _build_chain(k, lazy)
  return lazy if k == 0

  mapped = _map_lazy(->(x) { (x + k) % 1000003 }, lazy)
  bound = _bind_lazy(mapped, ->(x) { _defer(-> { (x * 2 + 1) % 1000003 }) })
  applied = _ap_lazy(
    _map_lazy(->(a) { ->(b) { (a + b) % 1000003 } }, bound),
    _defer(-> { k })
  )
  _build_chain(k - 1, applied)
end

def makeAction(_size)
  ->(count) {
    10.downto(1).reduce(0) do |acc, r|
      acc + _build_chain(count, _defer(-> { r })).call
    end
  }
end
