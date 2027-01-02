# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Just = Data.define(:value)

def _weighted_checksum(values)
  values.each_with_index.reduce(0) { |total, (v, i)| total + (1 + (i % 2)) * v }
end

def _map_maybe(f, value)
  value.nil? ? nil : Just.new(f.call(value.value))
end

def _apply_maybe(f, value)
  (f.nil? || value.nil?) ? nil : Just.new(f.value.call(value.value))
end

# Preserve the Array Traversable split/concat structure and eager callbacks.
def _traverse_maybe_go(values, callback, bottom, top)
  span = top - bottom
  return Just.new([]) if span == 0
  return _map_maybe(->(a) { [a] }, callback.call(values[bottom])) if span == 1

  if span == 2
    return _apply_maybe(
      _map_maybe(->(a) { ->(b) { [a, b] } }, callback.call(values[bottom])),
      callback.call(values[bottom + 1])
    )
  end

  if span == 3
    return _apply_maybe(
      _apply_maybe(
        _map_maybe(->(a) { ->(b) { ->(c) { [a, b, c] } } }, callback.call(values[bottom])),
        callback.call(values[bottom + 1])
      ),
      callback.call(values[bottom + 2])
    )
  end

  pivot = bottom + (span / 4) * 2
  _apply_maybe(
    _map_maybe(->(xs) { ->(ys) { xs + ys } }, _traverse_maybe_go(values, callback, bottom, pivot)),
    _traverse_maybe_go(values, callback, pivot, top)
  )
end

def _traverse_maybe(values, callback)
  _traverse_maybe_go(values, callback, 0, values.length)
end

def makeAction(size)
  fixture = Array.new(size) { |i| i + 1 }.freeze

  lambda do |count|
    selected = count == fixture.length ? fixture : fixture[0, count]
    rejected = count
    result = _traverse_maybe(
      selected,
      ->(value) { value == rejected ? nil : Just.new(value + 1) }
    )
    result.nil? ? -1 : _weighted_checksum(result.value)
  end
end
