# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) {
    m = count >> 1
    arr = Array.new(m, 0)
    i = 0
    while i < m
      arr[i] = (((i + 1) * 2) * 3 + 1) % 1000003
      i += 1
    end
    acc = 0
    i = 0
    while i < m
      acc = (acc + ((arr[i] + arr[m - 1 - i]) % 1000003)) % 1000003
      i += 1
    end
    acc
  }
end
