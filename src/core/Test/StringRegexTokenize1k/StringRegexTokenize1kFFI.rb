# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _tokenize_lengths(text, rx)
  rem = text
  lengths = []
  until rem.empty?
    m = rx.match(rem)
    break if m.nil?

    token_len = m.end(0)
    break if token_len == 0

    lengths << token_len
    rem = rem[token_len..]
  end
  lengths.freeze
end

def makeAction(size)
  fixture = ("let value42 = (alpha + beta9) * 123 - gamma\n" * size).freeze
  rx = %r{\A([a-zA-Z_][a-zA-Z0-9_]*|[0-9]+|[+*/=()-]+|[ \t\n]+)}

  ->(_count) do
    lengths = _tokenize_lengths(fixture, rx)
    lengths.each_with_index.reduce(0) { |acc, (len, idx)| acc + len * (1 + (idx % 3)) }
  end
end
