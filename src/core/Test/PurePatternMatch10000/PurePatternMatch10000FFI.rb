# frozen_string_literal: true

# FP-style native Ruby implementation (immutable ADT + structural pattern matching); preparation is outside the timed action.

Lit = Data.define(:a)
Neg = Data.define(:a)
Add = Data.define(:a, :b)
Sub = Data.define(:a, :b)
Mul = Data.define(:a, :b)
Select = Data.define(:a, :b, :c)

def _mk_op(i)
  case i % 6
  when 0 then Lit.new(i % 97)
  when 1 then Neg.new(i % 53)
  when 2 then Add.new(i % 41, i % 29)
  when 3 then Sub.new(i % 83, i % 19)
  when 4 then Mul.new(i % 17, (i % 13) + 1)
  else Select.new(i % 3, i % 61, i % 37)
  end
end

def _eval_op(op)
  case op
  in Lit(a) then a
  in Neg(a) then -a
  in Add(a, b) then a + b
  in Sub(a, b) then a - b
  in Mul(a, b) then a * b
  in Select(a, b, c) then a == 0 ? b : c
  end
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  ops = Array.new(n0) { |i| _mk_op(i) }.freeze
  ->(count) do
    xs = count == ops.length ? ops : ops[0, count > 0 ? count : 0]
    xs.reduce(0) { |acc, op| acc + _eval_op(op) }
  end
end
