# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _is_ident(code)
  (code >= 97 && code <= 122) ||
    (code >= 65 && code <= 90) ||
    (code >= 48 && code <= 57) ||
    code == 95
end

def _count_prefix(text)
  i = 0
  n = text.bytesize
  i += 1 while i < n && _is_ident(text.getbyte(i))
  i
end

def makeAction(size)
  fixture = ("alpha123 + beta_45 = gamma9; " * size).freeze

  ->(_count) do
    rem = fixture
    idx = 0
    acc = 0
    until rem.empty?
      code = rem.getbyte(0)
      tail = rem[1..]
      if _is_ident(code)
        rest_len = _count_prefix(tail)
        acc += (1 + rest_len) * (1 + (idx % 3)) + code
        rem = tail[rest_len..]
      else
        acc += code
        rem = tail
      end
      idx += 1
    end
    acc
  end
end
