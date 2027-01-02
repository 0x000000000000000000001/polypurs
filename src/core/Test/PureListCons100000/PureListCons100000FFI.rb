# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Cons = Data.define(:head, :tail)

def _build_list(count)
  acc = nil
  n = count
  while n > 0
    acc = Cons.new((n % 1000) + 1, acc)
    n -= 1
  end
  acc
end

def _fold_list(f, init, lst)
  acc = init
  cur = lst
  idx = 0
  until cur.nil?
    acc = f.call(idx).call(acc).call(cur.head)
    cur = cur.tail
    idx += 1
  end
  acc
end

def makeAction(_size)
  ->(count) do
    lst = _build_list(count)
    _fold_list(->(idx) { ->(total) { ->(x) { total + (1 + (idx % 2)) * x } } }, 0, lst)
  end
end
