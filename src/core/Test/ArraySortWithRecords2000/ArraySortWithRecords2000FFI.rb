# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

Item = Data.define(:rid, :score, :tag)

def makeAction(size)
  items = Array.new(size) { |i| Item.new(i, (i * 97 + 31) % 503, "item_#{i % 17}".freeze) }.freeze

  lambda do |count|
    xs = count == items.length ? items : items[0, count]
    ordered = xs.sort_by(&:score)
    ordered.each_with_index.reduce(0) do |acc, (r, i)|
      (acc + (i + 1) * (r.score + 1) + r.rid) % MOD
    end
  end
end
