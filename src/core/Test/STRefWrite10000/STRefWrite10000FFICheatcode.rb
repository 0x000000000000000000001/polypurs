# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

RefCell = Struct.new(:value)

def makeAction(_size)
  ->(count) do
    ref = RefCell.new(0)
    i = 1
    while i <= count
      ref.value = i
      i += 1
    end
    ref.value
  end
end
