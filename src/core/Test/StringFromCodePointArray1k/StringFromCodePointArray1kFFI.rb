# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _from_code_points(cps)
  cps.map { |cp| cp.chr(Encoding::UTF_8) }.join
end

def _checksum(text)
  text.each_char.reduce(0) { |total, ch| total + ch.ord }
end

def makeAction(size)
  sample = ("a😀é" * size) + "z"
  cps = sample.codepoints.freeze

  ->(_count) do
    _checksum(_from_code_points(cps))
  end
end
