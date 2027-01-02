# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(size)
  # Opcodes: 0=Push, 1=Add, 2=Sub, 3=Mul, 4=Mod, 5=Dup, 6=Swap, 7=Load, 8=Store, 9=Jnz, 10=Halt
  ops = [
    0, 8,
    0, 8,
    0, 8,
    0, 8,
    7, 7, 1, 4, 5,
    7, 1, 4, 8,
    7, 8,
    8,
    7, 7, 6, 2, 0, 1, 4,
    7, 1, 4, 8,
    7, 0, 2, 5, 8,
    9,
    7, 10
  ].freeze
  args = [
    size, 0,
    1, 1,
    2, 2,
    0, 3,
    1, 2, 0, 1000003, 0,
    3, 0, 1000003, 3,
    2, 1,
    2,
    1, 2, 0, 0, 1000003, 0, 1000003,
    3, 0, 1000003, 3,
    0, 1, 0, 0, 0,
    8,
    3, 0
  ].freeze
  prog_len = ops.length

  lambda do |_count|
    stack = Array.new(64, 0)
    regs = Array.new(8, 0)
    pc = 0
    sp = 0
    while pc < prog_len
      op = ops[pc]
      return sp > 0 ? stack[sp - 1] : regs[3] if op == 10

      if op == 0
        stack[sp] = args[pc]
        sp += 1
        pc += 1
      elsif op == 1
        stack[sp - 2] += stack[sp - 1]
        sp -= 1
        pc += 1
      elsif op == 2
        stack[sp - 2] -= stack[sp - 1]
        sp -= 1
        pc += 1
      elsif op == 3
        stack[sp - 2] = _i32(stack[sp - 2] * stack[sp - 1])
        sp -= 1
        pc += 1
      elsif op == 4
        stack[sp - 1] %= args[pc]
        pc += 1
      elsif op == 5
        stack[sp] = stack[sp - 1]
        sp += 1
        pc += 1
      elsif op == 6
        tmp = stack[sp - 2]
        stack[sp - 2] = stack[sp - 1]
        stack[sp - 1] = tmp
        pc += 1
      elsif op == 7
        stack[sp] = regs[args[pc]]
        sp += 1
        pc += 1
      elsif op == 8
        sp -= 1
        regs[args[pc]] = stack[sp]
        pc += 1
      elsif op == 9
        sp -= 1
        pc = stack[sp] != 0 ? args[pc] : pc + 1
      end
    end
    regs[3]
  end
end
