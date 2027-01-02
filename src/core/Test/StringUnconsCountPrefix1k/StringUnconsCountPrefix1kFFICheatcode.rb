# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = ("alpha123 + beta_45 = gamma9; " * size).freeze

  ->(_count) do
    pos = 0
    idx = 0
    acc = 0
    n = fixture.bytesize
    while pos < n
      code = fixture.getbyte(pos)
      pos += 1
      if (code >= 97 && code <= 122) ||
         (code >= 65 && code <= 90) ||
         (code >= 48 && code <= 57) ||
         code == 95
        start = pos
        while pos < n
          c = fixture.getbyte(pos)
          if (c >= 97 && c <= 122) ||
             (c >= 65 && c <= 90) ||
             (c >= 48 && c <= 57) ||
             c == 95
            pos += 1
          else
            break
          end
        end
        acc += (1 + (pos - start)) * (1 + (idx % 3)) + code
      else
        acc += code
      end
      idx += 1
    end
    acc
  end
end
