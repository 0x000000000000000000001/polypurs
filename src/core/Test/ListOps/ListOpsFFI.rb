# frozen_string_literal: true

# FP-style native Ruby implementation (immutable linked list).

Cons = Data.define(:head, :tail)

def _range(start)
  ->(stop) {
    stop.downto(start).reduce(nil) { |acc, curr| Cons.new(curr, acc) }
  }
end

def _filter_evens(lst)
  acc = nil
  cur = lst
  while cur
    acc = Cons.new(cur.head, acc) if cur.head.even?
    cur = cur.tail
  end
  acc
end

def _foldl(f)
  ->(init) {
    ->(lst) {
      acc = init
      cur = lst
      while cur
        acc = f.call(acc).call(cur.head)
        cur = cur.tail
      end
      acc
    }
  }
end

def runListOpsFFI(limit)
  n = limit.to_i
  _foldl(->(acc) { ->(x) { acc + x } }).call(0).call(_filter_evens(_range(1).call(n)))
end
