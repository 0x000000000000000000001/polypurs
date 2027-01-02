# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _insert_field(rec, key, val)
  rec.merge(key => val).freeze
end

def _delete_field(rec, key)
  rec.except(key).freeze
end

def _rename_field(rec, old_key, new_key)
  rec.transform_keys { |k| k == old_key ? new_key : k }.freeze
end

def _modify_field(rec, key, f)
  rec.merge(key => f.call(rec[key])).freeze
end

def makeAction(_size)
  base = { a: 10, b: "alpha", c: 99, d: true }.freeze
  ->(count) do
    (0...count).reduce(0) do |acc, i|
      r = _insert_field(base, :tag, "v1")
      r = _delete_field(r, :d)
      r = _rename_field(r, :c, :count)
      r = _modify_field(r, :a, ->(x) { x + i })
      r = _insert_field(r, :extra, i * 3 + 1)
      exp = { a: base[:a] + i, b: base[:b], count: base[:c], extra: i * 3 + 1, tag: "v1" }.freeze
      eq = r == exp ? 1 : 0
      (acc + r[:a] + r[:extra] + eq) % 1_000_003
    end
  end
end
