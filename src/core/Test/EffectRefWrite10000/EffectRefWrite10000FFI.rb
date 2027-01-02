# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Ref = Struct.new(:value)

def _new_ref(value)
  Ref.new(value)
end

def _read_ref(ref)
  ref.value
end

def _write_ref(value, ref)
  ref.value = value
end

def makeAction(_size)
  ->(count) do
    ref = _new_ref(0)
    (1..count).each { |i| _write_ref(i, ref) }
    _read_ref(ref)
  end
end
