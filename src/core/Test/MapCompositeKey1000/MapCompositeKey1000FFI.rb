# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

CompositeKey = Data.define(:num, :tag)

def makeAction(size)
  keys = Array.new(size) { |i| CompositeKey.new((i * 19) % 97, "tag_#{i % 29}") }.freeze

  ->(count) {
    xs = count == keys.length ? keys : keys[0, count]
    counts = xs.tally
    del_candidates = xs[0, 200].each_with_object({}) { |k, h| h[k] = true }.freeze
    filtered = counts.reject { |k, v| del_candidates.key?(k) && v % 3 == 0 }
    hit_sum = xs.reduce(0) { |acc, k| acc + filtered.fetch(k, 0) }
    fold_sum = filtered.reduce(0) { |acc, (k, v)| (acc + k.num * 7 + v) % 1000003 }
    (hit_sum + fold_sum) % 1000003
  }
end
