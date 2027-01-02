# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

Tree = Data.define(:leaf, :v, :l, :r)

def _build_tree(d, seed)
  return Tree.new(true, (seed * 17 + 3) % 997, nil, nil) if d <= 0

  Tree.new(
    false,
    (seed * 31 + d) % 997,
    _build_tree(d - 1, seed * 2 + 1),
    _build_tree(d - 1, seed * 2 + 2)
  )
end

def makeAction(depth)
  tree = _build_tree(depth, 5)

  lambda do |_count|
    out = []
    stack = [tree]
    until stack.empty?
      node = stack.pop
      out << node.v
      unless node.leaf
        stack << node.r
        stack << node.l
      end
    end
    acc = 0
    i = 0
    len = out.length
    while i < len
      acc = (acc * 31 + out[i]) % 1000003
      i += 1
    end
    acc
  end
end
