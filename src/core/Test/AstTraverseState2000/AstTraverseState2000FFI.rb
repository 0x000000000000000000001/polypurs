# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

LeafA = Data.define(:iv)
LeafB = Data.define(:iv)
AppNode = Data.define(:fn, :args)
LetNode = Data.define(:iv, :rhs, :body)
CaseNode = Data.define(:pairs, :fallback)

def _build(n, seed)
  return (seed % 2) == 0 ? LeafA.new(seed % 19) : LeafB.new(seed % 31) if n <= 1

  m = seed % 3
  if m == 0
    k = n - 1
    a = k / 3
    b = (k - a) / 2
    c = k - a - b
    AppNode.new(
      _build(a, (seed * 3 + 1) % MOD),
      [_build(b, (seed * 5 + 2) % MOD), _build(c, (seed * 7 + 3) % MOD)].freeze
    )
  elsif m == 1
    left_n = (n - 1) / 2
    right_n = n - 1 - left_n
    LetNode.new(
      seed % 97,
      _build(left_n, (seed * 11 + 5) % MOD),
      _build(right_n, (seed * 13 + 7) % MOD)
    )
  else
    k = n - 1
    a = k / 3
    b = (k - a) / 2
    c = k - a - b
    CaseNode.new(
      [[_build(a, (seed * 17 + 1) % MOD), _build(b, (seed * 19 + 2) % MOD)].freeze].freeze,
      _build(c, (seed * 23 + 3) % MOD)
    )
  end
end

def _rewrite(node, st)
  case node
  when LeafA
    [LeafA.new(node.iv), st]
  when LeafB
    [LeafB.new(node.iv), st]
  when AppNode
    fn, s = _rewrite(node.fn, st)
    args, s = node.args.reduce([[], s]) do |(acc, cur_s), ch|
      rch, next_s = _rewrite(ch, cur_s)
      [acc + [rch], next_s]
    end
    [AppNode.new(fn, args.freeze), s]
  when LetNode
    rhs, s1 = _rewrite(node.rhs, st)
    body, s2 = _rewrite(node.body, s1)
    [LetNode.new(node.iv + s2, rhs, body), s2 + 1]
  else
    pairs, s = node.pairs.reduce([[], st]) do |(acc, cur_s), (c, b)|
      rc, s1 = _rewrite(c, cur_s)
      rb, s2 = _rewrite(b, s1)
      [acc + [[rc, rb].freeze], s2]
    end
    rf, s = _rewrite(node.fallback, s)
    [CaseNode.new(pairs.freeze, rf), s]
  end
end

def _hash_node(node)
  case node
  when LeafA
    (node.iv * 3 + 1) % MOD
  when LeafB
    (node.iv * 5 + 2) % MOD
  when AppNode
    init = _hash_node(node.fn) * 7 + 3
    node.args.reduce(init) { |acc, ch| (acc * 31 + _hash_node(ch)) % MOD }
  when LetNode
    (node.iv * 11 + _hash_node(node.rhs) * 13 + _hash_node(node.body) * 17 + 5) % MOD
  else
    init = _hash_node(node.fallback) + 7
    node.pairs.reduce(init) { |acc, (c, b)| (acc * 29 + _hash_node(c) * 19 + _hash_node(b) * 23) % MOD }
  end
end

def makeAction(size)
  tree = _build(size, 17)

  lambda do |_count|
    rewritten, = _rewrite(tree, 1)
    _hash_node(rewritten)
  end
end
