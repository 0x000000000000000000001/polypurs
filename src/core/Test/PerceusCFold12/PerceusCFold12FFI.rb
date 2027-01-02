# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

FpExpr = Data.define(:tag, :val, :l, :r)

def _mk_expr(n, v)
  if n == 0
    return v == 0 ? FpExpr.new(0, 1, nil, nil) : FpExpr.new(1, v, nil, nil)
  end

  v_down = v > 1 ? v - 1 : 0
  FpExpr.new(2, 0, _mk_expr(n - 1, v + 1), _mk_expr(n - 1, v_down))
end

def _append_op(op, e1, e2)
  spine = []
  cur = e1
  while cur.tag == op
    spine << cur.l
    cur = cur.r
  end
  spine.reverse_each.reduce(FpExpr.new(op, 0, cur, e2)) { |acc, left| FpExpr.new(op, 0, left, acc) }
end

def _reassoc(e)
  return _append_op(e.tag, _reassoc(e.l), _reassoc(e.r)) if e.tag == 2 || e.tag == 3

  e
end

def _fold_binary(op, a, b)
  if op == 2
    return FpExpr.new(1, (a.val + b.val) % 1000003, nil, nil) if a.tag == 1 && b.tag == 1
    if a.tag == 1 && b.tag == 2
      if b.r.tag == 1
        return FpExpr.new(2, 0, FpExpr.new(1, (a.val + b.r.val) % 1000003, nil, nil), b.l)
      end
      if b.l.tag == 1
        return FpExpr.new(2, 0, FpExpr.new(1, (a.val + b.l.val) % 1000003, nil, nil), b.r)
      end
    end
    return FpExpr.new(2, 0, a, b)
  end
  return FpExpr.new(1, (a.val * b.val) % 1000003, nil, nil) if a.tag == 1 && b.tag == 1
  if a.tag == 1 && b.tag == 3
    if b.r.tag == 1
      return FpExpr.new(3, 0, FpExpr.new(1, (a.val * b.r.val) % 1000003, nil, nil), b.l)
    end
    if b.l.tag == 1
      return FpExpr.new(3, 0, FpExpr.new(1, (a.val * b.l.val) % 1000003, nil, nil), b.r)
    end
  end
  FpExpr.new(3, 0, a, b)
end

def _const_folding(root)
  frames = [[root, 0, nil]]
  last = root
  until frames.empty?
    node, state, left_res = frames.pop
    t = node.tag
    if t != 2 && t != 3
      last = node
    elsif state == 0
      frames << [node, 1, nil]
      frames << [node.l, 0, nil]
    elsif state == 1
      frames << [node, 2, last]
      frames << [node.r, 0, nil]
    else
      last = _fold_binary(t, left_res, last)
    end
  end
  last
end

def _eval_expr(root)
  frames = [[root, 0, 0]]
  last = 0
  until frames.empty?
    node, state, left_val = frames.pop
    t = node.tag
    if t == 0
      last = 0
    elsif t == 1
      last = node.val
    elsif state == 0
      frames << [node, 1, 0]
      frames << [node.l, 0, 0]
    elsif state == 1
      frames << [node, 2, last]
      frames << [node.r, 0, 0]
    else
      last = t == 2 ? (left_val + last) % 1000003 : (left_val * last) % 1000003
    end
  end
  last
end

def makeAction(_size)
  ->(count) {
    e = _mk_expr(count, 1)
    v1 = _eval_expr(e)
    v2 = _eval_expr(_const_folding(_reassoc(e)))
    (v1 * 3 + v2) % 1000003
  }
end
