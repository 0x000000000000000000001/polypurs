# frozen_string_literal: true
# FP-style native Ruby implementation (State monad combinators).

StateResult = Data.define(:val, :state)

GET_STATE = ->(s) { StateResult.new(s, s) }

def _run_state(state_m, s)
  state_m.call(s)
end

def _bind_state(state_m, g)
  ->(s) do
    r1 = state_m.call(s)
    g.call(r1.val).call(r1.state)
  end
end

def _pure_state(a)
  ->(s) { StateResult.new(a, s) }
end

def _put(next_s)
  ->(_s) { StateResult.new(nil, next_s) }
end

def _modify(f)
  _bind_state(GET_STATE, ->(s) { _put(f.call(s)) })
end

def _chain_modifications(n)
  return _pure_state(nil) if n == 0

  _bind_state(_modify(->(x) { x + 1 }), ->(_ignore) { _chain_modifications(n - 1) })
end

def _run_many_times(n, depth, acc)
  curr_n = n
  curr_acc = acc
  while curr_n > 0
    curr_acc += _run_state(_chain_modifications(depth), 0).state
    curr_n -= 1
  end
  curr_acc
end

def runStateMonadFFI(limit)
  _run_many_times(20, limit.to_i, 0)
end
