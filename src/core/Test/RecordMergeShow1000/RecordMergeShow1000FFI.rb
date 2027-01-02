# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

require "json"

def _show_bool(v)
  v ? "true" : "false"
end

def _show_rec(r)
  "{ a: #{r[:a]}, b: #{JSON.generate(r[:b])}, c: #{_show_bool(r[:c])}, d: #{r[:d]}, e: #{JSON.generate(r[:e])}, f: #{r[:f]} }"
end

def makeAction(_size)
  left = { a: 1, b: "hello", c: true }.freeze
  right = { d: 42, e: "world", f: 7 }.freeze
  ->(count) do
    (0...count).reduce(0) do |acc, i|
      merged = left.merge(right, a: left[:a] + i, f: right[:f] + i).freeze
      acc + _show_rec(merged).length
    end
  end
end
