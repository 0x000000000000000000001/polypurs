# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class ImpArena
  def initialize(init_cap)
    cap = init_cap > 16 ? init_cap : 16
    @cap = cap
    @color = Array.new(cap, 0)
    @left = Array.new(cap, 0)
    @key = Array.new(cap, 0)
    @val = Array.new(cap, 0)
    @right = Array.new(cap, 0)
    @color[0] = 1
    @length = 1
    @snaps = Array.new(1024, 0)
  end

  def grow
    extra = Array.new(@cap, 0)
    @color.concat(extra)
    @left.concat(extra)
    @key.concat(extra)
    @val.concat(extra)
    @right.concat(extra)
    @cap *= 2
  end

  def alloc(c, l, k, v, r)
    node_id = @length
    @length = node_id + 1
    grow if node_id >= @cap
    @color[node_id] = c
    @left[node_id] = l
    @key[node_id] = k
    @val[node_id] = v
    @right[node_id] = r
    node_id
  end

  def balance1(kv, vv, t, x)
    return 0 if x == 0

    xl = @left[x]
    xr = @right[x]
    xk = @key[x]
    xv = @val[x]
    if xl != 0 && @color[xl] == 0
      l_new = alloc(1, @left[xl], @key[xl], @val[xl], @right[xl])
      r_new = alloc(1, xr, kv, vv, t)
      return alloc(0, l_new, xk, xv, r_new)
    end
    if xr != 0 && @color[xr] == 0
      l_new = alloc(1, xl, xk, xv, @left[xr])
      r_new = alloc(1, @right[xr], kv, vv, t)
      return alloc(0, l_new, @key[xr], @val[xr], r_new)
    end
    l_new = alloc(0, xl, xk, xv, xr)
    alloc(1, l_new, kv, vv, t)
  end

  def balance2(t, kv, vv, x)
    return 0 if x == 0

    xl = @left[x]
    xr = @right[x]
    xk = @key[x]
    xv = @val[x]
    if xl != 0 && @color[xl] == 0
      l_new = alloc(1, t, kv, vv, @left[xl])
      r_new = alloc(1, @right[xl], xk, xv, xr)
      return alloc(0, l_new, @key[xl], @val[xl], r_new)
    end
    if xr != 0 && @color[xr] == 0
      l_new = alloc(1, t, kv, vv, xl)
      r_new = alloc(1, @left[xr], @key[xr], @val[xr], @right[xr])
      return alloc(0, l_new, xk, xv, r_new)
    end
    r_new = alloc(0, xl, xk, xv, xr)
    alloc(1, t, kv, vv, r_new)
  end

  def ins(t, kx, vx)
    return alloc(0, 0, kx, vx, 0) if t == 0

    tc = @color[t]
    tl = @left[t]
    tk = @key[t]
    tv = @val[t]
    tr = @right[t]
    if tc == 0
      return alloc(0, ins(tl, kx, vx), tk, tv, tr) if kx < tk
      return alloc(0, tl, tk, tv, ins(tr, kx, vx)) if tk < kx

      return alloc(0, tl, kx, vx, tr)
    end
    if kx < tk
      return balance1(tk, tv, tr, ins(tl, kx, vx)) if tl != 0 && @color[tl] == 0

      return alloc(1, ins(tl, kx, vx), tk, tv, tr)
    end
    if tk < kx
      return balance2(tl, tk, tv, ins(tr, kx, vx)) if tr != 0 && @color[tr] == 0

      return alloc(1, tl, tk, tv, ins(tr, kx, vx))
    end
    alloc(1, tl, kx, vx, tr)
  end

  def insert(t, k, v)
    was_red = t != 0 && @color[t] == 0
    res = ins(t, k, v)
    return alloc(1, @left[res], @key[res], @val[res], @right[res]) if was_red && res != 0

    res
  end

  def run(count)
    @length = 1
    need_snaps = (count / 5) + 4
    @snaps = Array.new(need_snaps, 0) if @snaps.length < need_snaps
    snaps = @snaps
    n_snaps = 0
    t = 0
    i = 0
    while i < count
      key = (i * 37 + 13) % count
      val = (i * 7 + 1) % 997
      t = insert(t, key, val)
      if i % 5 == 0
        snaps[n_snaps] = t
        n_snaps += 1
      end
      i += 1
    end
    snaps[n_snaps] = t
    n_snaps += 1
    keys = @key
    vals = @val
    lefts = @left
    rights = @right
    total = 0
    s = n_snaps - 1
    while s >= 0
      tr = snaps[s]
      acc = 0
      j = 12
      while j > 0
        k = (j * 167) % 2000
        cur = tr
        found = 0
        while cur != 0
          ck = keys[cur]
          if k < ck
            cur = lefts[cur]
          elsif ck < k
            cur = rights[cur]
          else
            found = vals[cur]
            break
          end
        end
        acc = (acc + found) % 1000003
        j -= 1
      end
      total = (total * 3 + acc) % 1000003
      s -= 1
    end
    total
  end
end

def makeAction(size)
  arena = ImpArena.new((size > 1 ? size : 1) * 32)

  ->(count) { arena.run(count) }
end
