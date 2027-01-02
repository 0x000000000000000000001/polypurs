# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size : 0
  tags = Array.new(n0, 0)
  a = Array.new(n0, 0)
  b = Array.new(n0, 0)
  c = Array.new(n0, 0)
  i = 0
  while i < n0
    t = i % 6
    tags[i] = t
    if t == 0
      a[i] = i % 97
    elsif t == 1
      a[i] = i % 53
    elsif t == 2
      a[i] = i % 41
      b[i] = i % 29
    elsif t == 3
      a[i] = i % 83
      b[i] = i % 19
    elsif t == 4
      a[i] = i % 17
      b[i] = (i % 13) + 1
    else
      a[i] = i % 3
      b[i] = i % 61
      c[i] = i % 37
    end
    i += 1
  end

  ->(count) do
    acc = 0
    j = 0
    while j < count
      t = tags[j]
      if t == 0
        acc += a[j]
      elsif t == 1
        acc -= a[j]
      elsif t == 2
        acc += a[j] + b[j]
      elsif t == 3
        acc += a[j] - b[j]
      elsif t == 4
        acc += a[j] * b[j]
      else
        acc += a[j] == 0 ? b[j] : c[j]
      end
      j += 1
    end
    acc
  end
end
