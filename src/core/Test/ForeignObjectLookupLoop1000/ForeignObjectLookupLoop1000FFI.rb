# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  obj = (0...size).each_with_object({}) { |i, h| h["k#{i}"] = i + 1 }.freeze
  queries = Array.new(size) { |i| "#{i.even? ? "k" : "m"}#{i}" }.freeze

  ->(count) do
    qs = count == queries.length ? queries : queries[0, count]
    qs.reduce(0) { |acc, k| acc + obj.fetch(k, 0) }
  end
end
