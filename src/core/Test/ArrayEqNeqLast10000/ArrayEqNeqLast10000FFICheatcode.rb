# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  left = Array.new(size) { |i| i + 1 }
  right = Array.new(size) { |i| i + 1 }
  right[size - 1] = size + 1 if size > 0

  lambda do |count|
    i = 0
    while i < count
      return 0 if left[i] != right[i]

      i += 1
    end
    1
  end
end
