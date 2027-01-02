# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _checksum(text)
  text.each_codepoint.reduce(0) { |total, cp| total + cp }
end

def makeAction(size)
  fixture = ("abc_foo_12" * size).freeze

  ->(_count) { _checksum(fixture.gsub("foo", "barbaz")) }
end
