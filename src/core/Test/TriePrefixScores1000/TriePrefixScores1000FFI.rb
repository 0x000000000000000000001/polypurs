# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _peek_or(idx, arr)
  (idx >= 0 && idx < arr.length) ? arr[idx] : 0
end

def _poke(idx, val, arr)
  arr[idx] = val if idx >= 0 && idx < arr.length
end

def _insert_word(pos, wlen, word, node, next_node, children, counts)
  return next_node if pos >= wlen

  ch = (pos >= 0 && pos < wlen) ? word[pos] : 0
  slot = node * 8 + ch
  nxt = _peek_or(slot, children)
  if nxt == -1
    allocated = next_node
    _poke(slot, allocated, children)
    _poke(allocated, 1, counts)
    return _insert_word(pos + 1, wlen, word, allocated, next_node + 1, children, counts)
  end
  c = _peek_or(nxt, counts)
  _poke(nxt, c + 1, counts)
  _insert_word(pos + 1, wlen, word, nxt, next_node, children, counts)
end

def _score_word(pos, wlen, word, node, acc, children, counts)
  return acc if pos >= wlen

  ch = (pos >= 0 && pos < wlen) ? word[pos] : 0
  nxt = _peek_or(node * 8 + ch, children)
  return acc if nxt == -1

  c = _peek_or(nxt, counts)
  _score_word(pos + 1, wlen, word, nxt, acc + c, children, counts)
end

def _run_st(f)
  f.call
end

def _trie_scores(words)
  compute = lambda do
    max_nodes = 6000
    children = Array.new(max_nodes * 8, -1)
    counts = Array.new(max_nodes, 0)
    words.reduce(1) do |next_node, w|
      _insert_word(0, w.length, w, 0, next_node, children, counts)
    end
    words.reduce(0) do |acc, w|
      (acc * 7 + _score_word(0, w.length, w, 0, 0, children, counts)) % 1000003
    end
  end
  _run_st(compute)
end

def makeAction(size)
  words = Array.new(size) do |i|
    Array.new(4 + (i % 5)) { |j| (i * (j + 3) + j * 5 + 1) % 8 }.freeze
  end.freeze

  lambda do |count|
    selected = count == words.length ? words : words[0, count]
    _i32(_trie_scores(selected))
  end
end
