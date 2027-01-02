# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Item = Data.define(:id, :name, :weight, :tag, :deps)

def _make_deps(i)
  return [].freeze if i == 0
  return [0].freeze if i == 1
  return [i - 1, i - 2].freeze if i < 5

  [i - 1, i - 2, (i * 7) % i, (i * 13 + 1) % i].freeze
end

def makeAction(size)
  items = Array.new(size) do |i|
    Item.new(
      id: i,
      name: "mod_#{i}",
      weight: (i * 17 + 3) % 97,
      tag: i % 7,
      deps: _make_deps(i)
    )
  end.freeze

  ->(count) {
    visited = Array.new(count, false)
    stk = (count - 1).downto(0).to_a
    sorted_items = []
    until stk.empty?
      top = stk.pop
      if !top.is_a?(Integer)
        sorted_items << top
      elsif top >= 0 && top < count && !visited[top]
        visited[top] = true
        it = items[top]
        stk << it
        it.deps.reverse_each { |dep| stk << dep }
      end
    end
    sorted_items.reduce(0) do |acc, it|
      (acc * 31 + it.id * 7 + it.weight + it.tag) % 1000003
    end
  }
end
