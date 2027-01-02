# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

State = Data.define(:i, :a, :b)
Err = Data.define
Done = Data.define(:val)
Loop = Data.define(:next_st)

ERR = Err.new

def _step(n, st)
  return Done.new((st.a * 7 + st.b * 13) % 1000003) if st.i >= n
  return ERR if st.a < 0

  Loop.new(
    State.new(
      st.i + 1,
      (st.a + st.b + st.i) % 1000003,
      (st.b * 3 + st.a + 1) % 1000003
    )
  )
end

def makeAction(_size)
  ->(count) do
    st = State.new(0, 1, 2)
    loop do
      res = _step(count, st)
      return -1 if res.is_a?(Err)
      return res.val if res.is_a?(Done)

      st = res.next_st
    end
  end
end
