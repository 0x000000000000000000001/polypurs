# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Tree = Data.define(:leaf, :v, :l, :r)
Cons = Data.define(:h, :t)

def _build_tree(d, seed)
  return Tree.new(true, (seed * 17 + 3) % 997, nil, nil) if d <= 0

  Tree.new(
    false,
    (seed * 31 + d) % 997,
    _build_tree(d - 1, seed * 2 + 1),
    _build_tree(d - 1, seed * 2 + 2)
  )
end

def _collect(t)
  if t.leaf
    ->(tail) { Cons.new(t.v, tail) }
  else
    ->(tail) { Cons.new(t.v, _collect(t.l).call(_collect(t.r).call(tail))) }
  end
end

def makeAction(depth)
  tree = _build_tree(depth, 5)

  lambda do |_count|
    xs = _collect(tree).call(nil)
    acc = 0
    until xs.nil?
      acc = (acc * 31 + xs.h) % 1000003
      xs = xs.t
    end
    acc
  end
end
