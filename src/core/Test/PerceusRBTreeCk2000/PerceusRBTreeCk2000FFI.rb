# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

FpTree = Data.define(:color, :left, :key, :val, :right)
FpList = Data.define(:head, :tail)

def _is_red(t)
  !t.nil? && t.color == 0
end

def _balance1(kv, vv, t, x)
  return nil if x.nil?

  if !x.left.nil? && x.left.color == 0
    ll = x.left
    return FpTree.new(
      0,
      FpTree.new(1, ll.left, ll.key, ll.val, ll.right),
      x.key,
      x.val,
      FpTree.new(1, x.right, kv, vv, t)
    )
  end
  if !x.right.nil? && x.right.color == 0
    lr = x.right
    return FpTree.new(
      0,
      FpTree.new(1, x.left, x.key, x.val, lr.left),
      lr.key,
      lr.val,
      FpTree.new(1, lr.right, kv, vv, t)
    )
  end
  FpTree.new(1, FpTree.new(0, x.left, x.key, x.val, x.right), kv, vv, t)
end

def _balance2(t, kv, vv, x)
  return nil if x.nil?

  if !x.left.nil? && x.left.color == 0
    rl = x.left
    return FpTree.new(
      0,
      FpTree.new(1, t, kv, vv, rl.left),
      rl.key,
      rl.val,
      FpTree.new(1, rl.right, x.key, x.val, x.right)
    )
  end
  if !x.right.nil? && x.right.color == 0
    rr = x.right
    return FpTree.new(
      0,
      FpTree.new(1, t, kv, vv, x.left),
      x.key,
      x.val,
      FpTree.new(1, rr.left, rr.key, rr.val, rr.right)
    )
  end
  FpTree.new(1, t, kv, vv, FpTree.new(0, x.left, x.key, x.val, x.right))
end

def _ins(t, kx, vx)
  return FpTree.new(0, nil, kx, vx, nil) if t.nil?

  if t.color == 0
    return FpTree.new(0, _ins(t.left, kx, vx), t.key, t.val, t.right) if kx < t.key
    return FpTree.new(0, t.left, t.key, t.val, _ins(t.right, kx, vx)) if t.key < kx

    return FpTree.new(0, t.left, kx, vx, t.right)
  end
  if kx < t.key
    return _balance1(t.key, t.val, t.right, _ins(t.left, kx, vx)) if _is_red(t.left)

    return FpTree.new(1, _ins(t.left, kx, vx), t.key, t.val, t.right)
  end
  if t.key < kx
    return _balance2(t.left, t.key, t.val, _ins(t.right, kx, vx)) if _is_red(t.right)

    return FpTree.new(1, t.left, t.key, t.val, _ins(t.right, kx, vx))
  end
  FpTree.new(1, t.left, kx, vx, t.right)
end

def _set_black(t)
  return nil if t.nil?

  FpTree.new(1, t.left, t.key, t.val, t.right)
end

def _insert(t, k, v)
  _is_red(t) ? _set_black(_ins(t, k, v)) : _ins(t, k, v)
end

def _find_val(t, k)
  return 0 if t.nil?
  return _find_val(t.left, k) if k < t.key
  return _find_val(t.right, k) if t.key < k

  t.val
end

def _lookup_sum(t, i, stride, acc)
  return acc if i <= 0

  v = _find_val(t, (i * stride) % 2000)
  _lookup_sum(t, i - 1, stride, (acc + v) % 1000003)
end

def _build_checkpoints(n)
  t_final, acc_final = (0...n).reduce([nil, nil]) do |state, i|
    t, acc = state
    key = (i * 37 + 13) % n
    t_next = _insert(t, key, (i * 7 + 1) % 997)
    acc_next = i % 5 == 0 ? FpList.new(t_next, acc) : acc
    [t_next, acc_next]
  end
  FpList.new(t_final, acc_final)
end

def _foldl(f, acc, xs)
  cur = xs
  res = acc
  until cur.nil?
    res = f.call(res, cur.head)
    cur = cur.tail
  end
  res
end

def makeAction(_size)
  ->(count) {
    snapshots = _build_checkpoints(count)
    _foldl(->(acc, tr) { (acc * 3 + _lookup_sum(tr, 12, 167, 0)) % 1000003 }, 0, snapshots)
  }
end
