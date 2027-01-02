# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _catch_effect(handler, action)
  action.call
rescue RuntimeError => e
  handler.call(e)
end

def _boom
  raise RuntimeError, "boom"
end

def makeAction(_size)
  ->(count) do
    (1..count).reduce(0) do |acc, i|
      acc + i + _catch_effect(->(e) { e.message.length }, -> { _boom })
    end
  end
end
