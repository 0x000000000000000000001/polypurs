# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = ("HelloWorld_PureScript2026 " * size).freeze

  ->(_count) do
    out = fixture.downcase
    total = 0
    i = 0
    n = out.bytesize
    while i < n
      total += out.getbyte(i)
      i += 1
    end
    total
  end
end
