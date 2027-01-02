# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  words = Array.new(size) { |i| "word_#{(i * 73 + 19) % 97}_#{i}".freeze }.freeze

  ->(count) do
    selected = count == words.length ? words : words.take(count)
    ordered = selected.sort
    ordered.each_with_index.reduce(0) do |acc, (s, idx)|
      acc + (1 + (idx % 3)) * (s.length * 17 + s.getbyte(5))
    end
  end
end
