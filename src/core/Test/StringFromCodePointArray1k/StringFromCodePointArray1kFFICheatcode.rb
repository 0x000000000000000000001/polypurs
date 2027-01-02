# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  sample = ("a😀é" * size) + "z"
  cps = sample.codepoints

  ->(_count) do
    rebuilt = cps.pack("U*")
    total = 0
    rebuilt.each_codepoint { |cp| total += cp }
    total
  end
end
