# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL map/set and two-list queue);
# preparation is outside the timed action.

ALPHABET = %w[a b c d].freeze
AvlNode = Data.define(:k, :v, :l, :r, :h)
QueueEntry = Data.define(:word, :dist)
Cons = Data.define(:head, :tail)

def _ht(t)
  t.nil? ? 0 : t.h
end

def _mk_map(k, v, l, r)
  hl = l.nil? ? 0 : l.h
  hr = r.nil? ? 0 : r.h
  AvlNode.new(k, v, l, r, 1 + (hl > hr ? hl : hr))
end

def _rot_r(n)
  l = n.l
  _mk_map(l.k, l.v, l.l, _mk_map(n.k, n.v, l.r, n.r))
end

def _rot_l(n)
  r = n.r
  _mk_map(r.k, r.v, _mk_map(n.k, n.v, n.l, r.l), r.r)
end

def _bal(k, v, l, r)
  d = _ht(l) - _ht(r)
  if d > 1
    if _ht(l.l) >= _ht(l.r)
      return _rot_r(_mk_map(k, v, l, r))
    end
    return _rot_r(_mk_map(k, v, _rot_l(l), r))
  end
  if d < -1
    if _ht(r.r) >= _ht(r.l)
      return _rot_l(_mk_map(k, v, l, r))
    end
    return _rot_l(_mk_map(k, v, l, _rot_r(r)))
  end
  _mk_map(k, v, l, r)
end

def _map_ins(t, k, v)
  return AvlNode.new(k, v, nil, nil, 1) if t.nil?

  tk = t.k
  if k < tk
    _bal(tk, t.v, _map_ins(t.l, k, v), t.r)
  elsif k > tk
    _bal(tk, t.v, t.l, _map_ins(t.r, k, v))
  else
    _mk_map(k, v, t.l, t.r)
  end
end

def _map_member(t, k)
  c = t
  while c
    ck = c.k
    if k < ck
      c = c.l
    elsif k > ck
      c = c.r
    else
      return true
    end
  end
  false
end

def _map_foldl(t, acc, f)
  return acc if t.nil?

  acc1 = _map_foldl(t.l, acc, f)
  acc2 = f.call(acc1, t.v)
  _map_foldl(t.r, acc2, f)
end

def _neighbors(dict_tree, word)
  (0...4).flat_map do |pos|
    orig = word[pos]
    pre = word[0, pos]
    suf = word[(pos + 1)..]
    ALPHABET.filter_map do |ch|
      next if ch == orig

      cand = "#{pre}#{ch}#{suf}"
      cand if _map_member(dict_tree, cand)
    end
  end
end

def makeAction(size)
  n0 = size > 0 ? size.to_i : 0
  vocab = (0...n0).filter_map do |i|
    next unless ((i * 7 + 3) % 10) < 7 || i == 0 || i == n0 - 1

    "#{ALPHABET[(i >> 6) & 3]}#{ALPHABET[(i >> 4) & 3]}#{ALPHABET[(i >> 2) & 3]}#{ALPHABET[i & 3]}"
  end.freeze

  ->(count) {
    return 0 if count <= 0

    nw = count < vocab.length ? count.to_i : vocab.length
    cur = nw == vocab.length ? vocab : vocab[0, nw]
    dict_tree = cur.reduce(nil) { |m, w| _map_ins(m, w, 1) }

    front = Cons.new(QueueEntry.new("aaaa", 0), nil)
    back = nil
    dists = _map_ins(nil, "aaaa", 0)

    loop do
      if front.nil?
        break if back.nil?

        while back
          front = Cons.new(back.head, front)
          back = back.tail
        end
      end
      entry = front.head
      front = front.tail
      w = entry.word
      next_d = entry.dist + 1

      dists, back = _neighbors(dict_tree, w).reduce([dists, back]) do |st, nb|
        dm, bk = st
        if _map_member(dm, nb)
          st
        else
          [_map_ins(dm, nb, next_d), Cons.new(QueueEntry.new(nb, next_d), bk)]
        end
      end
    end

    _map_foldl(dists, 0, ->(acc, d) { (acc * 31 + d + 1) % 1000003 })
  }
end
