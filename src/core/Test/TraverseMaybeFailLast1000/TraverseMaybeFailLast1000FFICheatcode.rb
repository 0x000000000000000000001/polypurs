# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  fixture = Array.new(size) { |i| i + 1 }.freeze

  lambda do |count|
    rejected = count
    result = Array.new(count, 0)
    valid = true
    i = 0
    while i < count
      value = fixture[i]
      valid = false if value == rejected
      result[i] = value + 1
      i += 1
    end
    return -1 unless valid

    total = 0
    i = 0
    while i < count
      total += (1 + (i & 1)) * result[i]
      i += 1
    end
    total
  end
end
