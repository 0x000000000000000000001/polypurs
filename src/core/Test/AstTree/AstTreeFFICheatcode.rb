# frozen_string_literal: true

# Imperative native Ruby implementation.

def _build_ast(n)
  return [0, 1] if n == 0

  [
    1,
    [2, [0, n], _build_ast(n - 1)],
    [3, _build_ast(n - 1), [0, 1]]
  ]
end

def _eval_ast(node)
  typ = node[0]
  if typ == 0
    node[1]
  elsif typ == 1
    _eval_ast(node[1]) + _eval_ast(node[2])
  elsif typ == 2
    _eval_ast(node[1]) * _eval_ast(node[2])
  elsif typ == 3
    _eval_ast(node[1]) - _eval_ast(node[2])
  else
    0
  end
end

def runAstTreeFFICheatcode(limit)
  _eval_ast(_build_ast(limit))
end
