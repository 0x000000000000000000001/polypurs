# frozen_string_literal: true
# FP-style native Ruby implementation; preparation is outside the timed action.

def _index_of(pattern, text)
  text.index(pattern)
end

def _from_maybe(fallback, maybe)
  maybe.nil? ? fallback : maybe
end

def makeAction(size)
  fixture = (("a" * size) + "needle").freeze

  ->(count) do
    text = count == size ? fixture : fixture[0, count] + "needle"
    _from_maybe(-1, _index_of("needle", text))
  end
end
