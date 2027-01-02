# frozen_string_literal: true

# FP-style native Ruby implementation (immutable linked-list Sieve of Eratosthenes).

Cons = Data.define(:head, :tail)

def _range_list(start_n, end_n)
  acc = nil
  curr = end_n
  while curr >= start_n
    acc = Cons.new(curr, acc)
    curr -= 1
  end
  acc
end

def _rev_list(lst)
  acc = nil
  cur = lst
  until cur.nil?
    acc = Cons.new(cur.head, acc)
    cur = cur.tail
  end
  acc
end

def _filter_list(pred, lst)
  acc = nil
  cur = lst
  until cur.nil?
    acc = Cons.new(cur.head, acc) if pred.call(cur.head)
    cur = cur.tail
  end
  _rev_list(acc)
end

def _sieve(lst)
  return nil if lst.nil?

  p = lst.head
  Cons.new(p, _sieve(_filter_list(->(x) { (x % p) != 0 }, lst.tail)))
end

def _sum_list(lst)
  acc = 0
  cur = lst
  until cur.nil?
    acc += cur.head
    cur = cur.tail
  end
  acc
end

def runPrimesFFI(limit)
  _sum_list(_sieve(_range_list(2, limit.to_i)))
end
