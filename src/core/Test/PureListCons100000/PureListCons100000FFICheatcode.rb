# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class Node
  attr_reader :head, :tail

  def initialize(head, tail)
    @head = head
    @tail = tail
  end
end

def makeAction(_size)
  ->(count) do
    lst = nil
    n = count
    while n > 0
      lst = Node.new((n % 1000) + 1, lst)
      n -= 1
    end
    total = 0
    idx = 0
    cur = lst
    until cur.nil?
      total += (1 + (idx & 1)) * cur.head
      cur = cur.tail
      idx += 1
    end
    total
  end
end
