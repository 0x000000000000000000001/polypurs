# frozen_string_literal: true

# FP-style native Ruby implementation (immutable linked list pipeline);
# preparation is outside the timed action.

Cons = Data.define(:head, :tail)

def _rev(xs)
  r = nil
  cur = xs
  while cur
    r = Cons.new(cur.head, r)
    cur = cur.tail
  end
  r
end

def _filter_evens(xs)
  ev = nil
  cur = xs
  while cur
    ev = Cons.new(cur.head, ev) if cur.head.even?
    cur = cur.tail
  end
  _rev(ev)
end

def _map_rev(f, xs)
  out = nil
  cur = xs
  while cur
    out = Cons.new(f.call(cur.head), out)
    cur = cur.tail
  end
  out
end

def _zip_fold_sum(a, b)
  acc = 0
  pa = a
  pb = b
  while pa && pb
    acc = (acc + ((pa.head + pb.head) % 1000003)) % 1000003
    pa = pa.tail
    pb = pb.tail
  end
  acc
end

def makeAction(_size)
  ->(count) {
    xs = count.downto(1).reduce(nil) { |acc, k| Cons.new(k, acc) }
    ev = _filter_evens(xs)
    mp = _map_rev(->(v) { (v * 3 + 1) % 1000003 }, ev)
    fwd = _rev(mp)
    _zip_fold_sum(fwd, mp)
  }
end
