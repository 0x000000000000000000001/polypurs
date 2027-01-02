# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

def makeAction(size)
  items = Array.new(size) { |i| [i, (i * 97 + 31) % 503, "item_#{i % 17}".freeze] }

  lambda do |count|
    out = items[0, count]
    out.sort_by! { |rec| rec[1] }
    acc = 0
    i = 0
    while i < count
      rec = out[i]
      acc = (acc + (i + 1) * (rec[1] + 1) + rec[0]) % MOD
      i += 1
    end
    acc
  end
end
