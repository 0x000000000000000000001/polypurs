# frozen_string_literal: true

# FP-style native Ruby implementation (two-list functional queue);
# preparation is outside the timed action.

Cons = Data.define(:head, :tail)
Entry = Data.define(:node, :depth)
EMPTY_NEIGHBORS = [].freeze

def _rev_list(xs)
  out = nil
  cur = xs
  until cur.nil?
    out = Cons.new(head: cur.head, tail: out)
    cur = cur.tail
  end
  out
end

def makeAction(size)
  n = size.to_i
  graph = (0...n).each_with_object({}) do |u, h|
    h[u] = [(u * 3 + 1) % n, (u * 7 + 5) % n, (u + 13) % n].freeze
  end.freeze

  ->(_count) do
    visited = { 0 => true }
    front = nil
    back = Cons.new(head: Entry.new(node: 0, depth: 0), tail: nil)
    acc = 0
    loop do
      if front.nil?
        break if back.nil?

        front = _rev_list(back)
        back = nil
      end
      entry = front.head
      front = front.tail
      node = entry.node
      depth = entry.depth
      (graph[node] || EMPTY_NEIGHBORS).each do |nxt|
        unless visited.key?(nxt)
          visited[nxt] = true
          back = Cons.new(head: Entry.new(node: nxt, depth: depth + 1), tail: back)
        end
      end
      acc = (acc + node * 17 + depth * 31) % 1_000_003
    end
    acc
  end
end
