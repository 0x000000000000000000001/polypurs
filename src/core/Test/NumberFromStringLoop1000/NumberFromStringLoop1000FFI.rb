# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _parse_num(s)
  return nil if s.strip.empty?

  n = Float(s, exception: false)
  n && n.finite? ? n : nil
end

def _make_sample(i)
  r = i % 4
  return "#{i % 97}.25" if r == 0
  return "-#{(i % 53) + 1}.5" if r == 1
  return "#{(i % 9) + 1}.5e2" if r == 2

  "badnum#{i}"
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  samples = Array.new(n0) { |i| _make_sample(i) }.freeze

  ->(count) {
    xs = count == samples.length ? samples : samples.take(count > 0 ? count : 0)
    total = xs.reduce(0.0) do |acc, s|
      v = _parse_num(s)
      acc + (v.nil? ? -1.0 : v)
    end
    (total * 100.0).floor
  }
end
