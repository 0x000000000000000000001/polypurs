# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  src = "+++++++++++++++++++++++++[>++++++++++++++++++++++++++++++++++++++++[>+++>+<<-]>.[->>+<<]<<-]>."
  src_len = src.bytesize

  lambda do |_count|
    # Opcodes: 0='>', 1='<', 2='+', 3='-', 4='.', 5='[', 6=']'
    ops = Array.new(src_len, 0)
    jmp = Array.new(src_len, 0)
    stk = Array.new(src_len, 0)
    sp = 0
    nops = 0
    i = 0
    while i < src_len
      b = src.getbyte(i)
      if b == 62
        ops[nops] = 0
        nops += 1
      elsif b == 60
        ops[nops] = 1
        nops += 1
      elsif b == 43
        ops[nops] = 2
        nops += 1
      elsif b == 45
        ops[nops] = 3
        nops += 1
      elsif b == 46
        ops[nops] = 4
        nops += 1
      elsif b == 91
        stk[sp] = nops
        sp += 1
        jmp[nops] = 0
        ops[nops] = 5
        nops += 1
      elsif b == 93
        sp -= 1
        o = stk[sp]
        jmp[o] = nops
        jmp[nops] = o
        ops[nops] = 6
        nops += 1
      end
      i += 1
    end

    tape = Array.new(256, 0)
    pc = 0
    dp = 0
    acc = 0
    while pc < nops
      op = ops[pc]
      if op == 0
        dp += 1
        pc += 1
      elsif op == 1
        dp -= 1
        pc += 1
      elsif op == 2
        tape[dp] = (tape[dp] + 1) & 255
        pc += 1
      elsif op == 3
        tape[dp] = (tape[dp] + 255) & 255
        pc += 1
      elsif op == 4
        acc = (acc * 31 + tape[dp]) % 1000003
        pc += 1
      elsif op == 5
        pc = tape[dp] == 0 ? jmp[pc] + 1 : pc + 1
      else
        pc = tape[dp] != 0 ? jmp[pc] + 1 : pc + 1
      end
    end
    acc
  end
end
