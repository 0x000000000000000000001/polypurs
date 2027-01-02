# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

RefCell = Struct.new(:value)

def _write_ref(value, ref)
  ref.value = value
end

def makeAction(_size)
  ->(count) do
    ref = RefCell.new(0)
    (1..count).each do |i|
      _write_ref(i, ref)
    end
    ref.value
  end
end
