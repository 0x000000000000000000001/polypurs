# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |t, (v, i)| t + (1 + (i % 2)) * v }
end

def _enum_from_to(lo, hi)
  (lo..hi).to_a.freeze
end

def makeAction(_size)
  ->(count) { _weighted_checksum(_enum_from_to(1, count)) }
end
