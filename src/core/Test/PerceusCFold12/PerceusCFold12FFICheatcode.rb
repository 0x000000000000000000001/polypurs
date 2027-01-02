# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

class ImpArena
  def initialize(init_cap)
    cap = init_cap > 1024 ? init_cap : 1024
    @cap = cap
    @tag = Array.new(cap, 0)
    @val = Array.new(cap, 0)
    @l = Array.new(cap, 0)
    @r = Array.new(cap, 0)
    @chain = Array.new(8192, 0)
    @stk_node = Array.new(16384, 0)
    @stk_state = Array.new(16384, 0)
    @stk_left = Array.new(16384, 0)
    @length = 0
  end

  def grow
    extra = Array.new(@cap, 0)
    @tag.concat(extra)
    @val.concat(extra)
    @l.concat(extra)
    @r.concat(extra)
    @cap *= 2
  end

  def mk(t, v, left, right)
    node_id = @length
    @length = node_id + 1
    grow if node_id >= @cap
    @tag[node_id] = t
    @val[node_id] = v
    @l[node_id] = left
    @r[node_id] = right
    node_id
  end

  def build(n, v)
    return v == 0 ? mk(0, 1, 0, 0) : mk(1, v, 0, 0) if n == 0

    left = build(n - 1, v + 1)
    right = build(n - 1, v > 1 ? v - 1 : 0)
    mk(2, 0, left, right)
  end

  def append_op(op, e1, e2)
    sp = 0
    cur = e1
    tag = @tag
    left = @l
    right = @r
    chain = @chain
    while tag[cur] == op
      chain.concat(Array.new(chain.length, 0)) if sp >= chain.length
      chain[sp] = left[cur]
      sp += 1
      cur = right[cur]
    end
    res = mk(op, 0, cur, e2)
    i = sp - 1
    while i >= 0
      res = mk(op, 0, chain[i], res)
      i -= 1
    end
    res
  end

  def reassoc(node_id)
    t = @tag[node_id]
    if t == 2 || t == 3
      left = reassoc(@l[node_id])
      right = reassoc(@r[node_id])
      return append_op(t, left, right)
    end
    node_id
  end

  def ensure_stack(sp)
    return if sp < @stk_node.length

    extra = Array.new(@stk_node.length, 0)
    @stk_node.concat(extra)
    @stk_state.concat(extra)
    @stk_left.concat(extra)
  end

  def fold(root)
    stk_node = @stk_node
    stk_state = @stk_state
    stk_left = @stk_left
    tag = @tag
    val = @val
    left = @l
    right = @r
    stk_node[0] = root
    stk_state[0] = 0
    sp = 1
    last = root
    while sp > 0
      top = sp - 1
      node_id = stk_node[top]
      st = stk_state[top]
      t = tag[node_id]
      if t != 2 && t != 3
        last = node_id
        sp -= 1
      elsif st == 0
        stk_state[top] = 1
        ensure_stack(sp)
        stk_node[sp] = left[node_id]
        stk_state[sp] = 0
        sp += 1
      elsif st == 1
        stk_left[top] = last
        stk_state[top] = 2
        ensure_stack(sp)
        stk_node[sp] = right[node_id]
        stk_state[sp] = 0
        sp += 1
      else
        a = stk_left[top]
        b = last
        sp -= 1
        ta = tag[a]
        tb = tag[b]
        if t == 2
          if ta == 1 && tb == 1
            last = mk(1, (val[a] + val[b]) % 1000003, 0, 0)
          elsif ta == 1 && tb == 2
            br = right[b]
            bl = left[b]
            if tag[br] == 1
              c = mk(1, (val[a] + val[br]) % 1000003, 0, 0)
              last = mk(2, 0, c, bl)
            elsif tag[bl] == 1
              c = mk(1, (val[a] + val[bl]) % 1000003, 0, 0)
              last = mk(2, 0, c, br)
            else
              last = mk(2, 0, a, b)
            end
          else
            last = mk(2, 0, a, b)
          end
        elsif ta == 1 && tb == 1
          last = mk(1, (val[a] * val[b]) % 1000003, 0, 0)
        elsif ta == 1 && tb == 3
          br = right[b]
          bl = left[b]
          if tag[br] == 1
            c = mk(1, (val[a] * val[br]) % 1000003, 0, 0)
            last = mk(3, 0, c, bl)
          elsif tag[bl] == 1
            c = mk(1, (val[a] * val[bl]) % 1000003, 0, 0)
            last = mk(3, 0, c, br)
          else
            last = mk(3, 0, a, b)
          end
        else
          last = mk(3, 0, a, b)
        end
      end
    end
    last
  end

  def eval_expr(root)
    stk_node = @stk_node
    stk_state = @stk_state
    stk_left = @stk_left
    tag = @tag
    val = @val
    left = @l
    right = @r
    stk_node[0] = root
    stk_state[0] = 0
    sp = 1
    last = 0
    while sp > 0
      top = sp - 1
      node_id = stk_node[top]
      st = stk_state[top]
      t = tag[node_id]
      if t == 0
        last = 0
        sp -= 1
      elsif t == 1
        last = val[node_id]
        sp -= 1
      elsif st == 0
        stk_state[top] = 1
        ensure_stack(sp)
        stk_node[sp] = left[node_id]
        stk_state[sp] = 0
        sp += 1
      elsif st == 1
        stk_left[top] = last
        stk_state[top] = 2
        ensure_stack(sp)
        stk_node[sp] = right[node_id]
        stk_state[sp] = 0
        sp += 1
      else
        a = stk_left[top]
        b = last
        sp -= 1
        last = t == 2 ? (a + b) % 1000003 : (a * b) % 1000003
      end
    end
    last
  end

  def run(n)
    @length = 0
    e = build(n, 1)
    v1 = eval_expr(e)
    v2 = eval_expr(fold(reassoc(e)))
    (v1 * 3 + v2) % 1000003
  end
end

def makeAction(_size)
  arena = ImpArena.new(65536)

  ->(count) { arena.run(count) }
end
