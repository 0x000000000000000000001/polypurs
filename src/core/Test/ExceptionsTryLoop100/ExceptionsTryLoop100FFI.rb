# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

TryResult = Data.define(:ok, :val)

def _try_effect(fn)
  TryResult.new(true, fn.call)
rescue StandardError => e
  TryResult.new(false, e)
end

def _step(acc, i)
  res = _try_effect(-> { acc + i })
  res.ok ? res.val : acc
end

def makeAction(_size)
  ->(count) { (1..count).reduce(0) { |acc, i| _step(acc, i) } }
end
