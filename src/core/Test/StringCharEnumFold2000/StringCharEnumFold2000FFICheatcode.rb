# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  big = "Hello_World_0123_éàü_PureScript_" * size

  ->(_count) do
    n = big.length
    codes = Array.new(n, 0)
    i = 0
    big.each_codepoint do |c|
      codes[i] =
        if c >= 97 && c <= 122
          c - 32
        elsif c >= 65 && c <= 90
          c + 32
        elsif c >= 224 && c <= 246
          c - 32
        else
          c
        end
      i += 1
    end
    h = 0
    i = 0
    while i < n
      h = (h * 31 + codes[i]) % 1000003
      i += 1
    end
    (h + n) % 1000003
  end
end
