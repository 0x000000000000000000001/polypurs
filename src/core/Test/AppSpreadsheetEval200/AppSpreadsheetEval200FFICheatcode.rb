# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def _eval_cell(idx, vals)
  cached = vals[idx]
  return cached unless cached.nil?

  v = if idx < 20
        3 + ((idx * 11 + 5) % 47)
      else
        case idx % 5
        when 0
          a = _eval_cell(idx - 1, vals)
          b = (_eval_cell(idx - 7, vals) * 3) % MOD
          (a + b) % MOD
        when 1
          k = idx > 8 ? idx - 8 : 0
          s = 0
          while k < idx
            s = (s + _eval_cell(k, vals)) % MOD
            k += 1
          end
          s
        when 2
          c = _eval_cell(idx - 3, vals)
          if (c & 1) == 0
            (_eval_cell(idx - 2, vals) + 11) % MOD
          else
            (_eval_cell(idx - 5, vals) * 2) % MOD
          end
        when 3
          a = _eval_cell((idx * 3) % idx, vals)
          b = (_eval_cell(idx - 1, vals) + 1) % MOD
          (a * b) % MOD
        else
          k = idx > 5 ? idx - 5 : 0
          s = 0
          while k < idx
            s = (s + _eval_cell(k, vals)) % MOD
            k += 1
          end
          (s + _eval_cell(idx - 9, vals)) % MOD
        end
      end
  vals[idx] = v
  v
end

def makeAction(_size)
  lambda do |count|
    vals = Array.new(count)
    acc = 0
    i = 0
    while i < count
      acc = (acc * 7 + _eval_cell(i, vals)) % MOD
      i += 1
    end
    acc
  end
end
