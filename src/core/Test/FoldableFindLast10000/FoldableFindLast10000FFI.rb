# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  data = (1..size).to_a.freeze

  ->(count) do
    xs = count == data.length ? data : data[0, count]
    a = xs.find { |x| x == 9999 }
    b = xs.find { |x| x == -1 }
    (a.nil? ? 0 : a) + (b.nil? ? -1 : b)
  end
end
