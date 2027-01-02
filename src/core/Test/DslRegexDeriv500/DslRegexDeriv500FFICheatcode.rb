# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

class ImpArena
  # Tags: 0=Empty, 1=Eps, 2=Lit, 3=Alt, 4=Seq, 5=Star
  def initialize(init_cap)
    cap = init_cap > 1024 ? init_cap : 1024
    @cap = cap
    @tag = Array.new(cap, 0)
    @ch = Array.new(cap, 0)
    @a = Array.new(cap, 0)
    @b = Array.new(cap, 0)
    @length = 0
  end

  def grow
    ext = @cap
    @tag.concat(Array.new(ext, 0))
    @ch.concat(Array.new(ext, 0))
    @a.concat(Array.new(ext, 0))
    @b.concat(Array.new(ext, 0))
    @cap *= 2
  end

  def mk(t, c, a, b)
    nid = @length
    @length = nid + 1
    grow if nid >= @cap
    @tag[nid] = t
    @ch[nid] = c
    @a[nid] = a
    @b[nid] = b
    nid
  end

  def eq(x, y)
    return true if x == y

    tx = @tag[x]
    return false if tx != @tag[y]
    return true if tx <= 1
    return @ch[x] == @ch[y] if tx == 2
    return eq(@a[x], @a[y]) if tx == 5

    eq(@a[x], @a[y]) && eq(@b[x], @b[y])
  end

  def nullable(nid)
    t = @tag[nid]
    return false if t == 0 || t == 2
    return true if t == 1 || t == 5
    return nullable(@a[nid]) || nullable(@b[nid]) if t == 3

    nullable(@a[nid]) && nullable(@b[nid])
  end

  def alt(a, b)
    return b if @tag[a] == 0
    return a if @tag[b] == 0
    return a if eq(a, b)

    mk(3, 0, a, b)
  end

  def seq(a, b)
    ta = @tag[a]
    tb = @tag[b]
    return 0 if ta == 0 || tb == 0
    return b if ta == 1
    return a if tb == 1

    mk(4, 0, a, b)
  end

  def deriv(c, nid)
    t = @tag[nid]
    return 0 if t <= 1
    return @ch[nid] == c ? 1 : 0 if t == 2

    if t == 3
      da = deriv(c, @a[nid])
      db = deriv(c, @b[nid])
      return alt(da, db)
    end
    if t == 4
      ra = @a[nid]
      rb = @b[nid]
      da = seq(deriv(c, ra), rb)
      return nullable(ra) ? alt(da, deriv(c, rb)) : da
    end
    seq(deriv(c, @a[nid]), nid)
  end

  def run(samples, count)
    acc = 0
    i = 0
    while i < count
      @length = 0
      mk(0, 0, 0, 0)  # 0 = Empty
      mk(1, 0, 0, 0)  # 1 = Eps
      la = mk(2, 97, 0, 0)  # 'a'
      lb = mk(2, 98, 0, 0)  # 'b'
      ab = mk(5, 0, mk(3, 0, la, lb), 0)
      p4 = mk(4, 0, mk(2, 98, 0, 0), ab)
      p3 = mk(4, 0, mk(2, 98, 0, 0), p4)
      p2 = mk(4, 0, mk(2, 97, 0, 0), p3)
      cur = mk(4, 0, ab, p2)
      s = samples[i]
      n = s.bytesize
      j = 0
      while j < n
        break if @tag[cur] == 0

        cur = deriv(s.getbyte(j), cur)
        j += 1
      end
      if @tag[cur] != 0 && nullable(cur)
        acc = (acc * 3 + 1) % MOD
      else
        acc = (acc * 3) % MOD
      end
      i += 1
    end
    acc
  end
end

def makeAction(size)
  bodies = %w[aababbaaba bbbaabaaab abababbbaa aaaaaaaaab bababababb].freeze
  samples = Array.new(size) do |i|
    body = bodies[i % 5]
    ((i & 1) == 0 ? "#{body}ab" : "ba#{body}").freeze
  end.freeze
  arena = ImpArena.new(2048)

  ->(count) { arena.run(samples, count) }
end
