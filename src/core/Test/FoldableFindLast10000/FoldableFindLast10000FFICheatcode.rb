# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  data = (1..size).to_a

  ->(count) do
    a = 0
    i = 0
    while i < count
      if data[i] == 9999
        a = data[i]
        break
      end
      i += 1
    end
    b = -1
    i = 0
    while i < count
      if data[i] == -1
        b = data[i]
        break
      end
      i += 1
    end
    a + b
  end
end
