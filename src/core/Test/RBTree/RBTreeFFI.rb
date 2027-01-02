# frozen_string_literal: true

# FP-style native Ruby implementation (persistent Okasaki Red-Black Tree).

Tree = Data.define(:color, :left, :value, :right)

def _balance(c, a, x, b)
  if c == 1
    if !a.nil? && a.color == 0
      al = a.left
      if !al.nil? && al.color == 0
        return Tree.new(0, Tree.new(1, al.left, al.value, al.right), a.value, Tree.new(1, a.right, x, b))
      end
      ar = a.right
      if !ar.nil? && ar.color == 0
        return Tree.new(0, Tree.new(1, a.left, a.value, ar.left), ar.value, Tree.new(1, ar.right, x, b))
      end
    end
    if !b.nil? && b.color == 0
      bl = b.left
      if !bl.nil? && bl.color == 0
        return Tree.new(0, Tree.new(1, a, x, bl.left), bl.value, Tree.new(1, bl.right, b.value, b.right))
      end
      br = b.right
      if !br.nil? && br.color == 0
        return Tree.new(0, Tree.new(1, a, x, b.left), b.value, Tree.new(1, br.left, br.value, br.right))
      end
    end
  end
  Tree.new(c, a, x, b)
end

def _ins(x, t)
  return Tree.new(0, nil, x, nil) if t.nil?
  return _balance(t.color, _ins(x, t.left), t.value, t.right) if x < t.value
  return _balance(t.color, t.left, t.value, _ins(x, t.right)) if x > t.value

  t
end

def _insert(x, t)
  res = _ins(x, t)
  Tree.new(1, res.left, res.value, res.right)
end

def _depth(t)
  return 0 if t.nil?

  ld = _depth(t.left)
  rd = _depth(t.right)
  1 + (ld > rd ? ld : rd)
end

def runRBTreeFFI(limit)
  n = limit.to_i
  acc = nil
  i = n
  while i > 0
    acc = _insert(i, acc)
    i -= 1
  end
  _depth(acc)
end
