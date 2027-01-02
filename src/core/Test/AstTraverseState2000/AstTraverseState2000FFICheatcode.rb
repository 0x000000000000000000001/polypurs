# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

def _build(n, seed)
  return (seed % 2) == 0 ? [0, seed % 19] : [1, seed % 31] if n <= 1

  m = seed % 3
  if m == 0
    k = n - 1
    a = k / 3
    b = (k - a) / 2
    c = k - a - b
    [
      2,
      _build(a, (seed * 3 + 1) % MOD),
      [_build(b, (seed * 5 + 2) % MOD), _build(c, (seed * 7 + 3) % MOD)]
    ]
  elsif m == 1
    left_n = (n - 1) / 2
    right_n = n - 1 - left_n
    [
      3,
      seed % 97,
      _build(left_n, (seed * 11 + 5) % MOD),
      _build(right_n, (seed * 13 + 7) % MOD)
    ]
  else
    k = n - 1
    a = k / 3
    b = (k - a) / 2
    c = k - a - b
    [
      4,
      [[_build(a, (seed * 17 + 1) % MOD), _build(b, (seed * 19 + 2) % MOD)]],
      _build(c, (seed * 23 + 3) % MOD)
    ]
  end
end

def _rw(node, st)
  tag = node[0]
  return [tag, node[1]] if tag <= 1

  if tag == 2
    a = _rw(node[1], st)
    src_args = node[2]
    n = src_args.length
    args = Array.new(n)
    i = 0
    while i < n
      args[i] = _rw(src_args[i], st)
      i += 1
    end
    return [2, a, args]
  end
  if tag == 3
    a = _rw(node[2], st)
    b = _rw(node[3], st)
    v = node[1] + st[0]
    st[0] += 1
    return [3, v, a, b]
  end
  src_pairs = node[1]
  n = src_pairs.length
  pairs = Array.new(n)
  i = 0
  while i < n
    pair = src_pairs[i]
    pairs[i] = [_rw(pair[0], st), _rw(pair[1], st)]
    i += 1
  end
  [4, pairs, _rw(node[2], st)]
end

def _hash_node(node)
  tag = node[0]
  return (node[1] * 3 + 1) % MOD if tag == 0
  return (node[1] * 5 + 2) % MOD if tag == 1

  if tag == 2
    acc = _hash_node(node[1]) * 7 + 3
    args = node[2]
    n = args.length
    i = 0
    while i < n
      acc = (acc * 31 + _hash_node(args[i])) % MOD
      i += 1
    end
    return acc
  end
  if tag == 3
    return (node[1] * 11 + _hash_node(node[2]) * 13 + _hash_node(node[3]) * 17 + 5) % MOD
  end

  acc = _hash_node(node[2]) + 7
  pairs = node[1]
  n = pairs.length
  i = 0
  while i < n
    pair = pairs[i]
    acc = (acc * 29 + _hash_node(pair[0]) * 19 + _hash_node(pair[1]) * 23) % MOD
    i += 1
  end
  acc
end

def makeAction(size)
  tree = _build(size, 17)

  lambda do |_count|
    st = [1]
    _hash_node(_rw(tree, st))
  end
end
