# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

FpOp = Data.define(:tag, :arg)
FpState = Data.define(:pc, :sp)
FpStep = Data.define(:done, :next_st, :res)

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _peek_or(idx, arr)
  (idx >= 0 && idx < arr.length) ? arr[idx] : 0
end

def _poke(idx, val, arr)
  arr[idx] = val if idx >= 0 && idx < arr.length
end

def _tail_rec(f, init)
  st = init
  loop do
    r = f.call(st)
    return r.res if r.done

    st = r.next_st
  end
end

def makeAction(size)
  # Tags: 0=Push, 1=Add, 2=Sub, 3=Mul, 4=Mod, 5=Dup, 6=Swap, 7=Load, 8=Store, 9=Jnz, 10=Halt
  prog = [
    FpOp.new(0, size), FpOp.new(8, 0),
    FpOp.new(0, 1), FpOp.new(8, 1),
    FpOp.new(0, 2), FpOp.new(8, 2),
    FpOp.new(0, 0), FpOp.new(8, 3),
    FpOp.new(7, 1), FpOp.new(7, 2), FpOp.new(1, 0), FpOp.new(4, 1000003), FpOp.new(5, 0),
    FpOp.new(7, 3), FpOp.new(1, 0), FpOp.new(4, 1000003), FpOp.new(8, 3),
    FpOp.new(7, 2), FpOp.new(8, 1),
    FpOp.new(8, 2),
    FpOp.new(7, 1), FpOp.new(7, 2), FpOp.new(6, 0), FpOp.new(2, 0), FpOp.new(0, 1000003), FpOp.new(1, 0), FpOp.new(4, 1000003),
    FpOp.new(7, 3), FpOp.new(1, 0), FpOp.new(4, 1000003), FpOp.new(8, 3),
    FpOp.new(7, 0), FpOp.new(0, 1), FpOp.new(2, 0), FpOp.new(5, 0), FpOp.new(8, 0),
    FpOp.new(9, 8),
    FpOp.new(7, 3), FpOp.new(10, 0)
  ].freeze
  prog_len = prog.length

  lambda do |_count|
    stack = Array.new(64, 0)
    regs = Array.new(8, 0)

    step = lambda do |st|
      return FpStep.new(true, nil, _peek_or(3, regs)) if st.pc < 0 || st.pc >= prog_len

      op = prog[st.pc]
      tag = op.tag
      if tag == 10
        FpStep.new(true, nil, st.sp > 0 ? _peek_or(st.sp - 1, stack) : _peek_or(3, regs))
      elsif tag == 0
        _poke(st.sp, op.arg, stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp + 1), 0)
      elsif tag == 1
        b = _peek_or(st.sp - 1, stack)
        a = _peek_or(st.sp - 2, stack)
        _poke(st.sp - 2, a + b, stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp - 1), 0)
      elsif tag == 2
        b = _peek_or(st.sp - 1, stack)
        a = _peek_or(st.sp - 2, stack)
        _poke(st.sp - 2, a - b, stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp - 1), 0)
      elsif tag == 3
        b = _peek_or(st.sp - 1, stack)
        a = _peek_or(st.sp - 2, stack)
        _poke(st.sp - 2, _i32(a * b), stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp - 1), 0)
      elsif tag == 4
        a = _peek_or(st.sp - 1, stack)
        _poke(st.sp - 1, a % op.arg, stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp), 0)
      elsif tag == 5
        a = _peek_or(st.sp - 1, stack)
        _poke(st.sp, a, stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp + 1), 0)
      elsif tag == 6
        b = _peek_or(st.sp - 1, stack)
        a = _peek_or(st.sp - 2, stack)
        _poke(st.sp - 2, b, stack)
        _poke(st.sp - 1, a, stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp), 0)
      elsif tag == 7
        v = _peek_or(op.arg, regs)
        _poke(st.sp, v, stack)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp + 1), 0)
      elsif tag == 8
        v = _peek_or(st.sp - 1, stack)
        _poke(op.arg, v, regs)
        FpStep.new(false, FpState.new(st.pc + 1, st.sp - 1), 0)
      elsif tag == 9
        v = _peek_or(st.sp - 1, stack)
        FpStep.new(false, FpState.new(v != 0 ? op.arg : st.pc + 1, st.sp - 1), 0)
      else
        FpStep.new(true, nil, _peek_or(3, regs))
      end
    end

    _tail_rec(step, FpState.new(0, 0))
  end
end
