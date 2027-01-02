# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

FpInstr = Data.define(:tag, :target)
FpState = Data.define(:pc, :dp, :acc)
FpStep = Data.define(:done, :next_st, :res)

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

# Tags: 0=IncPtr, 1=DecPtr, 2=IncByte, 3=DecByte, 4=Emit, 5=JmpZ, 6=JmpNZ
def _parse_loop(src, i, n, ops, stk)
  return if i >= n

  ch = src[i]
  if ch == ">"
    ops << FpInstr.new(0, 0)
  elsif ch == "<"
    ops << FpInstr.new(1, 0)
  elsif ch == "+"
    ops << FpInstr.new(2, 0)
  elsif ch == "-"
    ops << FpInstr.new(3, 0)
  elsif ch == "."
    ops << FpInstr.new(4, 0)
  elsif ch == "["
    pos = ops.length
    stk << pos
    ops << FpInstr.new(5, 0)
  elsif ch == "]" && !stk.empty?
    open_pos = stk.pop
    pos = ops.length
    ops[open_pos] = FpInstr.new(5, pos)
    ops << FpInstr.new(6, open_pos)
  end
  _parse_loop(src, i + 1, n, ops, stk)
end

def _parse_bf(src)
  ops = []
  stk = []
  _parse_loop(src, 0, src.length, ops, stk)
  ops.freeze
end

def _exec_bf(code)
  tape = Array.new(256, 0)
  n = code.length

  step = lambda do |st|
    return FpStep.new(true, nil, st.acc) if st.pc < 0 || st.pc >= n

    instr = code[st.pc]
    tag = instr.tag
    if tag == 0
      FpStep.new(false, FpState.new(st.pc + 1, st.dp + 1, st.acc), 0)
    elsif tag == 1
      FpStep.new(false, FpState.new(st.pc + 1, st.dp - 1, st.acc), 0)
    elsif tag == 2
      v = _peek_or(st.dp, tape)
      _poke(st.dp, (v + 1) % 256, tape)
      FpStep.new(false, FpState.new(st.pc + 1, st.dp, st.acc), 0)
    elsif tag == 3
      v = _peek_or(st.dp, tape)
      _poke(st.dp, (v + 255) % 256, tape)
      FpStep.new(false, FpState.new(st.pc + 1, st.dp, st.acc), 0)
    elsif tag == 4
      v = _peek_or(st.dp, tape)
      FpStep.new(false, FpState.new(st.pc + 1, st.dp, (st.acc * 31 + v) % 1000003), 0)
    elsif tag == 5
      v = _peek_or(st.dp, tape)
      next_pc = v == 0 ? instr.target + 1 : st.pc + 1
      FpStep.new(false, FpState.new(next_pc, st.dp, st.acc), 0)
    elsif tag == 6
      v = _peek_or(st.dp, tape)
      next_pc = v != 0 ? instr.target + 1 : st.pc + 1
      FpStep.new(false, FpState.new(next_pc, st.dp, st.acc), 0)
    else
      FpStep.new(true, nil, st.acc)
    end
  end

  _tail_rec(step, FpState.new(0, 0, 0))
end

def makeAction(_size)
  src = "+++++++++++++++++++++++++[>++++++++++++++++++++++++++++++++++++++++[>+++>+<<-]>.[->>+<<]<<-]>."

  lambda do |_count|
    _exec_bf(_parse_bf(src))
  end
end
