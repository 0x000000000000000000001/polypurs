# frozen_string_literal: true

# FP-style native Ruby implementation.

def _force(lazy)
  lazy.call
end

def _defer(fn)
  fn
end

def _build_thunks(depth, acc)
  (0...depth).reduce(acc) do |cur, _|
    _defer(-> { _force(cur) + 1 })
  end
end

def runLazyEvaluationFFI(limit)
  n = limit.to_i
  (0...n).reduce(0) do |acc, _|
    acc + _force(_build_thunks(1000, _defer(-> { 0 })))
  end
end
