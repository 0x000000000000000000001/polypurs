# frozen_string_literal: true

# Imperative native Ruby implementation (in-place mutable Red-Black Tree nodes).

class RBNode
  attr_accessor :color, :left, :value, :right

  def initialize(color, left, value, right)
    @color = color
    @left = left
    @value = value
    @right = right
  end
end

def _balance(node)
  if node.color == 1
    a = node.left
    b = node.right
    if !a.nil? && a.color == 0
      al = a.left
      if !al.nil? && al.color == 0
        al.color = 1
        node.left = a.right
        a.right = node
        return a
      end
      ar = a.right
      if !ar.nil? && ar.color == 0
        a.color = 1
        a.right = ar.left
        node.left = ar.right
        ar.left = a
        ar.right = node
        return ar
      end
    end
    if !b.nil? && b.color == 0
      bl = b.left
      if !bl.nil? && bl.color == 0
        b.color = 1
        node.right = bl.left
        b.left = bl.right
        bl.left = node
        bl.right = b
        return bl
      end
      br = b.right
      if !br.nil? && br.color == 0
        br.color = 1
        node.right = b.left
        b.left = node
        return b
      end
    end
  end
  node
end

def _ins(x, t)
  return RBNode.new(0, nil, x, nil) if t.nil?

  if x < t.value
    t.left = _ins(x, t.left)
    return _balance(t)
  end
  if x > t.value
    t.right = _ins(x, t.right)
    return _balance(t)
  end
  t
end

def _depth(t)
  return 0 if t.nil?

  ld = _depth(t.left)
  rd = _depth(t.right)
  1 + (ld > rd ? ld : rd)
end

def runRBTreeFFICheatcode(limit)
  n = limit.to_i
  root = nil
  i = n
  while i > 0
    root = _ins(i, root)
    root.color = 1
    i -= 1
  end
  _depth(root)
end
