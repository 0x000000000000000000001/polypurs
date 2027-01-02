# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

require "json"

def _checksum(text)
  text.each_codepoint.reduce(0) { |total, cp| total + cp }
end

def _show_str(text)
  JSON.generate(text)
end

def makeAction(size)
  fixture = ("line\"a\\b\tc\n123456789" * size).freeze

  ->(_count) { _checksum(_show_str(fixture)) }
end
