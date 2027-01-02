# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

VmState = Data.define(:r0, :r1, :acc)
Result = Data.define(:ok, :st, :err)

def _step_vm(st, op)
  kind = op % 5
  if kind == 0
    Result.new(
      true,
      VmState.new(
        (st.r0 + op * 3 + 7) % 1000003,
        st.r1,
        (st.acc + st.r0) % 1000003
      ),
      ""
    )
  elsif kind == 1
    Result.new(
      true,
      VmState.new(
        st.r0,
        (st.r1 + st.r0 + 11) % 1000003,
        (st.acc + st.r1) % 1000003
      ),
      ""
    )
  elsif kind == 2
    Result.new(
      true,
      VmState.new(
        (st.r0 * 3 + st.r1 + 1) % 1000003,
        st.r1,
        st.acc
      ),
      ""
    )
  elsif kind == 3
    inner =
      if (op % 15) == 3
        Result.new(false, nil, "trap")
      else
        Result.new(true, VmState.new(st.r0, st.r1, (st.acc + op) % 1000003), "")
      end
    return inner if inner.ok

    Result.new(true, VmState.new(st.r0, st.r1, (st.acc + 17) % 1000003), "")
  else
    Result.new(
      true,
      VmState.new(st.r1, st.r0, (st.acc + st.r0 + st.r1) % 1000003),
      ""
    )
  end
end

def makeAction(size)
  ops = Array.new(size) { |i| (i * 37 + 13) % 997 }.freeze

  lambda do |count|
    selected = count == ops.length ? ops : ops[0, count]
    init = Result.new(true, VmState.new(42, 43, 0), "")
    res = selected.reduce(init) do |acc, op|
      acc.ok && !acc.st.nil? ? _step_vm(acc.st, op) : acc
    end
    return -1 if !res.ok || res.st.nil?

    (res.st.acc + res.st.r0 * 7 + res.st.r1 * 13) % 1000003
  end
end
