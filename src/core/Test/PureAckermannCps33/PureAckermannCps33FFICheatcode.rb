# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(count) do
    stack = [count]
    n = 3
    until stack.empty?
      m = stack.pop
      if m == 0
        n += 1
      elsif n == 0
        stack.push(m - 1)
        n = 1
      else
        stack.push(m - 1)
        stack.push(m)
        n -= 1
      end
    end
    n
  end
end
