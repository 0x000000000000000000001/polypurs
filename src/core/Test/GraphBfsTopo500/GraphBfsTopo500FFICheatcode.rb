# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  n = size.to_i
  adj = Array.new(n * 3, 0)
  u = 0
  while u < n
    base0 = u * 3
    adj[base0] = (u * 3 + 1) % n
    adj[base0 + 1] = (u * 7 + 5) % n
    adj[base0 + 2] = (u + 13) % n
    u += 1
  end

  ->(count) do
    vis = Array.new(count, false)
    q_node = Array.new(count, 0)
    q_depth = Array.new(count, 0)
    head = 0
    tail = 1
    acc = 0
    vis[0] = true
    while head < tail
      node = q_node[head]
      depth = q_depth[head]
      head += 1
      base = node * 3
      nd = depth + 1
      k = 0
      while k < 3
        nxt = adj[base + k]
        unless vis[nxt]
          vis[nxt] = true
          q_node[tail] = nxt
          q_depth[tail] = nd
          tail += 1
        end
        k += 1
      end
      acc = (acc + node * 17 + depth * 31) % 1_000_003
    end
    acc
  end
end
