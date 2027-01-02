# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) do
    acc = 0
    i = 1
    while i <= count
      begin
        raise RuntimeError, "boom"
      rescue RuntimeError => e
        acc += i + e.message.length
      end
      i += 1
    end
    acc
  end
end
