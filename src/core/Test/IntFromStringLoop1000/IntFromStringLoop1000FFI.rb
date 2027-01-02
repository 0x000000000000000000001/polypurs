# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

INT_RE = /\A-?\d+\z/

def _parse_strict_int(s)
  return nil unless INT_RE.match?(s)

  v = s.to_i
  v >= -2147483648 && v <= 2147483647 ? v : nil
end

def _make_sample(i)
  case i % 4
  when 0
    (i * 13 + 7).to_s
  when 1
    (-(i * 7 + 3)).to_s
  when 2
    "notanint#{i}"
  else
    (i * 5 + 11).to_s
  end
end

def makeAction(size)
  samples = Array.new(size) { |i| _make_sample(i) }.freeze

  ->(count) {
    xs = count == samples.length ? samples : samples[0, count]
    xs.reduce(0) do |acc, s|
      v = _parse_strict_int(s)
      acc + (v.nil? ? -1 : v)
    end
  }
end
