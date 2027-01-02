# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

CmdGet  = Data.define(:k)
CmdPut  = Data.define(:arg, :next_free)
CmdEmit = Data.define(:arg, :next_free)

Pure   = Data.define(:val)
Impure = Data.define(:cmd)
Bind   = Data.define(:sub, :cont)

Cont = Data.define(:k, :rest)

PURE_FN = ->(a) { Pure.new(a) }

def _pure(a)
  Pure.new(a)
end

def _bind_free(m, k)
  Bind.new(m, k)
end

def _get_state
  Impure.new(CmdGet.new(PURE_FN))
end

def _put_state(s)
  Impure.new(CmdPut.new(s, Pure.new(s)))
end

def _emit_val(v)
  Impure.new(CmdEmit.new(v, Pure.new(v)))
end

def _step_program(x)
  _bind_free(
    _get_state,
    ->(s) do
      s_next = (s + x * 3 + 7) % MOD
      _bind_free(
        _put_state(s_next),
        ->(_u) { (x % 4) == 0 ? _emit_val(s_next) : _pure(s_next) }
      )
    end
  )
end

def _make_step_cont(idx)
  ->(_u) { _step_program(idx) }
end

def _build_chain(n, acc0)
  (0...n).reduce(acc0) { |acc, i| _bind_free(acc, _make_step_cont(i)) }
end

def _run_free(st0, em0, prog0)
  st = st0
  em = em0
  prog = prog0
  stk = nil
  loop do
    case prog
    when Pure
      return (st * 7 + em) % MOD if stk.nil?

      k = stk.k
      stk = stk.rest
      prog = k.call(prog.val)
    when Bind
      stk = Cont.new(prog.cont, stk)
      prog = prog.sub
    else
      cmd = prog.cmd
      case cmd
      when CmdGet
        prog = cmd.k.call(st)
      when CmdPut
        st = cmd.arg
        prog = cmd.next_free
      else
        em = (em * 31 + cmd.arg) % MOD
        prog = cmd.next_free
      end
    end
  end
end

def makeAction(_size)
  ->(count) do
    prog = _build_chain(count, _pure(0))
    _run_free(17, 0, prog)
  end
end
