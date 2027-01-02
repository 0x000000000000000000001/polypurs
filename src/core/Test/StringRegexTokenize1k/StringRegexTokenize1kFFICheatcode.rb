# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = "let value42 = (alpha + beta9) * 123 - gamma\n" * size
  rx = %r{\G(?:[a-zA-Z_][a-zA-Z0-9_]*|[0-9]+|[+*/=()-]+|[ \t\n]+)}

  ->(_count) do
    pos = 0
    n = fixture.length
    idx = 0
    acc = 0
    while pos < n
      m = rx.match(fixture, pos)
      break if m.nil?

      end_pos = m.end(0)
      token_len = end_pos - pos
      break if token_len == 0

      acc += token_len * (1 + (idx % 3))
      pos = end_pos
      idx += 1
    end
    acc
  end
end
