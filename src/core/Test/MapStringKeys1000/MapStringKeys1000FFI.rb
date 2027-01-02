# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _add_pair(acc, kv)
  k, v = kv
  acc[k] = acc.fetch(k, 0) + v
  acc
end

def makeAction(_size)
  pa = Array.new(500) { |i| ["key_#{(i * 37) % 500}", i + 1].freeze }.freeze
  pb = Array.new(500) { |i| ["key_#{250 + ((i * 41) % 500)}", i * 2 + 3].freeze }.freeze
  qs = Array.new(1000) { |i| "key_#{(i * 53) % 800}" }.freeze

  ->(_count) {
    ma = pa.reduce({}) { |acc, kv| _add_pair(acc, kv) }
    mb = pb.reduce({}) { |acc, kv| _add_pair(acc, kv) }
    merged = ma.merge(mb) { |_k, va, vb| va + vb }
    filtered = merged.select { |k, v| k.length >= 5 && v.odd? }
    hit_sum = qs.reduce(0) { |acc, k| acc + filtered.fetch(k, 0) }
    fold_sum = filtered.reduce(0) { |acc, (k, v)| (acc + k.length + v) % 1000003 }
    (hit_sum + fold_sum) % 1000003
  }
end
