# frozen_string_literal: true

# FP-style native Ruby implementation.

Val = Data.define(:value)
Add = Data.define(:left, :right)
Mul = Data.define(:left, :right)
Sub = Data.define(:left, :right)

def _build_tree(n)
  return Val.new(1) if n == 0

  Add.new(
    Mul.new(Val.new(n), _build_tree(n - 1)),
    Sub.new(_build_tree(n - 1), Val.new(1))
  )
end

def _evaluate(tree)
  case tree
  when Val
    tree.value
  when Add
    _evaluate(tree.left) + _evaluate(tree.right)
  when Mul
    _evaluate(tree.left) * _evaluate(tree.right)
  when Sub
    _evaluate(tree.left) - _evaluate(tree.right)
  else
    raise ArgumentError, "Invalid expression"
  end
end

def runAstTreeFFI(depth)
  _evaluate(_build_tree(depth))
end
