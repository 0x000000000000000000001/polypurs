# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  pairs = Array.new(size) { |i| ["k#{i}", i + 1] }

  ->(count) do
    obj = {}
    i = 0
    while i < count
      pair = pairs[i]
      obj[pair[0]] = pair[1]
      i += 1
    end
    total = 0
    sz = 0
    obj.each_value do |v|
      total += v
      sz += 1
    end
    total + sz
  end
end
