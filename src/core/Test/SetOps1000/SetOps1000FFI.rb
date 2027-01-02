# frozen_string_literal: true
# FP-style native Ruby implementation (immutable Set algebra); preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size : 0
  as_vals = Array.new(n0) { |i| (i * 37 + 11) % 1500 }.freeze
  bs_vals = Array.new(n0) { |i| 500 + ((i * 43 + 7) % 1500) }.freeze
  qs_vals = Array.new(n0) { |i| (i * 29) % 2200 }.freeze

  ->(count) do
    n = count > 0 ? count : 0
    a_slice = n == as_vals.length ? as_vals : as_vals[0, n]
    b_slice = n == bs_vals.length ? bs_vals : bs_vals[0, n]
    q_slice = n == qs_vals.length ? qs_vals : qs_vals[0, n]
    sa = Set.new(a_slice).freeze
    sb = Set.new(b_slice).freeze
    su = (sa | sb).freeze
    si = (sa & sb).freeze
    sd = (sa - sb).freeze
    hits = q_slice.count { |x| su.include?(x) }
    s1 = si.reduce(0) { |acc, x| (acc + x) % 1000003 }
    s2 = sd.reduce(0) { |acc, x| (acc + x) % 1000003 }
    (hits * 13 + s1 + s2 + su.size) % 1000003
  end
end
