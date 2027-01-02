# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _show_num(x)
  s = x.to_s
  !s.include?(".") && !s.include?("e") && !s.include?("E") ? "#{s}.0" : s
end

def _make_num(i)
  r = i % 4
  return (i % 97) + 0.25 if r == 0
  return -((i % 53) + 1 + 0.5) if r == 1
  return ((i % 89) + 1).to_f if r == 2

  (i % 41) + 0.75
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  nums = Array.new(n0) { |i| _make_num(i) }.freeze

  ->(count) {
    xs = count == nums.length ? nums : nums.take(count > 0 ? count : 0)
    xs.reduce(0) { |acc, x| acc + _show_num(x).length }
  }
end
