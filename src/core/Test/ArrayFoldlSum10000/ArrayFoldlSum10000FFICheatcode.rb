# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inp = Array.new(size) { |i| i + 1 }

  lambda do |count|
    total = 0
    i = 0
    while i < count
      total += inp[i]
      i += 1
    end
    total
  end
end
