# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Ref = Struct.new(:v)
Loop = Data.define(:next_i)
Done = Data.define(:val)

def makeAction(_size)
  ->(count) do
    ref = Ref.new(1)
    step = ->(i) do
      return Done.new(ref.v) if i >= count

      ref.v = (ref.v * 3 + i + 7) % 1000003
      Loop.new(i + 1)
    end

    cur = 0
    loop do
      res = step.call(cur)
      return res.val if res.is_a?(Done)

      cur = res.next_i
    end
  end
end
