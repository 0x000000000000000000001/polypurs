# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class ImpArena
  def initialize(init_cap)
    cap = init_cap > 1024 ? init_cap : 1024
    @cap = cap
    @tag = Array.new(cap, 0)
    @val = Array.new(cap, 0)
    @a = Array.new(cap, 0)
    @b = Array.new(cap, 0)
    @length = 0
  end

  def grow
    extra = Array.new(@cap, 0)
    @tag.concat(extra)
    @val.concat(extra)
    @a.concat(extra)
    @b.concat(extra)
    @cap *= 2
  end

  def mk(t, v, a, b)
    node_id = @length
    @length = node_id + 1
    grow if node_id >= @cap
    @tag[node_id] = t
    @val[node_id] = v
    @a[node_id] = a
    @b[node_id] = b
    node_id
  end

  def pown(a, n)
    acc = 1
    k = n
    while k > 0
      acc = (acc * a) % 1000003
      k -= 1
    end
    acc
  end

  def add(a, b)
    ta = @tag[a]
    tb = @tag[b]
    return mk(0, (@val[a] + @val[b]) % 1000003, 0, 0) if ta == 0 && tb == 0
    return b if ta == 0 && @val[a] == 0
    return a if tb == 0 && @val[b] == 0
    return add(b, a) if tb == 0
    if ta == 0 && tb == 2
      ba = @a[b]
      if @tag[ba] == 0
        c = mk(0, (@val[a] + @val[ba]) % 1000003, 0, 0)
        return add(c, @b[b])
      end
    end
    return add(@a[b], add(a, @b[b])) if tb == 2 && @tag[@a[b]] == 0
    return add(@a[a], add(@b[a], b)) if ta == 2

    mk(2, 0, a, b)
  end

  def mul(a, b)
    ta = @tag[a]
    tb = @tag[b]
    return mk(0, (@val[a] * @val[b]) % 1000003, 0, 0) if ta == 0 && tb == 0
    return mk(0, 0, 0, 0) if (ta == 0 && @val[a] == 0) || (tb == 0 && @val[b] == 0)
    return b if ta == 0 && @val[a] == 1
    return a if tb == 0 && @val[b] == 1
    return mul(b, a) if tb == 0
    if ta == 0 && tb == 3
      ba = @a[b]
      if @tag[ba] == 0
        c = mk(0, (@val[a] * @val[ba]) % 1000003, 0, 0)
        return mul(c, @b[b])
      end
    end
    return mul(@a[b], mul(a, @b[b])) if tb == 3 && @tag[@a[b]] == 0
    return mul(@a[a], mul(@b[a], b)) if ta == 3

    mk(3, 0, a, b)
  end

  def pow(a, b)
    ta = @tag[a]
    tb = @tag[b]
    return mk(0, pown(@val[a], @val[b]), 0, 0) if ta == 0 && tb == 0
    return mk(0, 1, 0, 0) if tb == 0 && @val[b] == 0
    return a if tb == 0 && @val[b] == 1
    return mk(0, 0, 0, 0) if ta == 0 && @val[a] == 0

    mk(4, 0, a, b)
  end

  def ln(a)
    return mk(0, 0, 0, 0) if @tag[a] == 0 && @val[a] == 1

    mk(5, 0, a, 0)
  end

  def deriv(x, node_id)
    t = @tag[node_id]
    return mk(0, 0, 0, 0) if t == 0
    return mk(0, @val[node_id] == x ? 1 : 0, 0, 0) if t == 1

    ea = @a[node_id]
    eb = @b[node_id]
    return add(deriv(x, ea), deriv(x, eb)) if t == 2
    if t == 3
      db = deriv(x, eb)
      da = deriv(x, ea)
      return add(mul(ea, db), mul(eb, da))
    end
    if t == 4
      p1 = pow(ea, eb)
      da = deriv(x, ea)
      neg1 = mk(0, -1, 0, 0)
      t1 = mul(mul(eb, da), pow(ea, neg1))
      db = deriv(x, eb)
      t2 = mul(ln(ea), db)
      return mul(p1, add(t1, t2))
    end
    da = deriv(x, ea)
    neg1 = mk(0, -1, 0, 0)
    mul(da, pow(ea, neg1))
  end

  def count_nodes(node_id)
    t = @tag[node_id]
    return 1 if t <= 1
    return 1 + count_nodes(@a[node_id]) if t == 5

    1 + count_nodes(@a[node_id]) + count_nodes(@b[node_id])
  end

  def run(n)
    @length = 0
    v1 = mk(1, 1, 0, 0)
    v2 = mk(1, 1, 0, 0)
    e = mk(4, 0, v1, v2)
    acc = 0
    i = 0
    while i < n
      e = deriv(1, e)
      acc = (acc * 31 + count_nodes(e)) % 1000003
      i += 1
    end
    acc
  end
end

def makeAction(_size)
  arena = ImpArena.new(8192)

  ->(count) { arena.run(count) }
end
