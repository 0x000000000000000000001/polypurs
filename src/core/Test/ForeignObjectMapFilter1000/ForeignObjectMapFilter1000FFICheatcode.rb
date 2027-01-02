# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  obj = {}
  idx = 0
  while idx < size
    obj["k#{idx}"] = idx + 1
    idx += 1
  end

  ->(_count) do
    out = {}
    obj.each do |k, raw|
      v = raw * 3 + 1
      out[k] = v if (v & 1) == 0
    end
    total = 0
    sz = 0
    out.each_value do |v|
      total += v
      sz += 1
    end
    total + sz
  end
end
