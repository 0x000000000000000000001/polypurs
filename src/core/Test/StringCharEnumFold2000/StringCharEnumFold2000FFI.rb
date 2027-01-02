# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _transform_code(code)
  return code - 32 if code >= 97 && code <= 122
  return code + 32 if code >= 65 && code <= 90
  return code - 32 if code >= 224 && code <= 246

  code
end

def makeAction(size)
  big = ("Hello_World_0123_éàü_PureScript_" * size).freeze

  ->(_count) do
    rebuilt = big.each_char.map { |c| _transform_code(c.ord).chr(Encoding::UTF_8) }.join
    h = rebuilt.each_char.reduce(0) { |acc, c| (acc * 31 + c.ord) % 1000003 }
    (h + rebuilt.length) % 1000003
  end
end
