# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inputs = Array.new(size) do |i|
    "user_#{i} sent msg_#{(i * 17) % 99} with code_#{(i * 31) % 500}".freeze
  end
  rx = /([a-z]+)_([0-9]+)/

  ->(count) do
    acc = 0
    i = 0
    while i < count
      out = inputs[i].gsub(rx, '[\1:\2]')
      acc = (acc + out.length) % 1000003
      i += 1
    end
    acc
  end
end
