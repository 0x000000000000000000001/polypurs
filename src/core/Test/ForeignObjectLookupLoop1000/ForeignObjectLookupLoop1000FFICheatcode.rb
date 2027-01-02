# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  obj = {}
  queries = Array.new(size)
  idx = 0
  while idx < size
    obj["k#{idx}"] = idx + 1
    queries[idx] = (idx & 1) == 0 ? "k#{idx}" : "m#{idx}"
    idx += 1
  end

  ->(count) do
    acc = 0
    i = 0
    while i < count
      v = obj[queries[i]]
      acc += v unless v.nil?
      i += 1
    end
    acc
  end
end
