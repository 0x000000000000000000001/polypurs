# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inputs = Array.new(size) do |i|
    "user_#{i} sent msg_#{(i * 17) % 99} with code_#{(i * 31) % 500}".freeze
  end.freeze
  rx = /([a-z]+)_([0-9]+)/

  ->(count) do
    selected = count == inputs.length ? inputs : inputs[0, count]
    selected.reduce(0) do |acc, s|
      out = s.gsub(rx) { "[#{Regexp.last_match(1)}:#{Regexp.last_match(2)}]" }
      (acc + out.length) % 1000003
    end
  end
end
