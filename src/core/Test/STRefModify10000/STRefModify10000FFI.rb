# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

RefCell = Struct.new(:value)

def _modify_ref(callback, ref)
  ref.value = callback.call(ref.value)
end

def makeAction(_size)
  ->(count) do
    ref = RefCell.new(0)
    count.times do
      _modify_ref(->(value) { value + 1 }, ref)
    end
    ref.value
  end
end
