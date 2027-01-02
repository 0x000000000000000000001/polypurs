# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

Item = Struct.new(:id, :name, :weight, :tag, :deps)

def makeAction(size)
  items = Array.new(size)
  i = 0
  while i < size
    deps = if i == 0
             []
           elsif i == 1
             [0]
           elsif i < 5
             [i - 1, i - 2]
           else
             [i - 1, i - 2, (i * 7) % i, (i * 13 + 1) % i]
           end
    items[i] = Item.new(i, "mod_#{i}", (i * 17 + 3) % 97, i % 7, deps)
    i += 1
  end

  ->(count) {
    visited = Array.new(count, false)
    stk = Array.new(count, 0)
    k = 0
    while k < count
      stk[k] = count - 1 - k
      k += 1
    end
    acc = 0
    until stk.empty?
      top = stk.pop
      if !top.is_a?(Integer)
        acc = (acc * 31 + top.id * 7 + top.weight + top.tag) % 1000003
      elsif top >= 0 && top < count && !visited[top]
        visited[top] = true
        it = items[top]
        stk << it
        deps = it.deps
        j = deps.length - 1
        while j >= 0
          stk << deps[j]
          j -= 1
        end
      end
    end
    acc
  }
end
