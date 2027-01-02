# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Ref = Struct.new(:value)

def _modify_ref(callback, ref)
  ref.value = callback.call(ref.value)
end

def makeAction(_size)
  ->(count) do
    ref = Ref.new(0)
    count.times { _modify_ref(->(value) { value + 1 }, ref) }
    ref.value
  end
end
