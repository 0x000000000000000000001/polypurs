# frozen_string_literal: true

# FP-style native Ruby implementation (RowToList dictionary dispatch).

RowListDict = Data.define(:keys_impl)

DICT_NIL = RowListDict.new(keys_impl: ->(_proxy) { 0 })

def _dict_cons(dict_tail)
  RowListDict.new(keys_impl: ->(_proxy) { 1 + dict_tail.keys_impl.call(nil) })
end

def _keys(dict, _record)
  dict.keys_impl.call(nil)
end

def runRowToListFFI(_limit)
  rec = { a: 1, b: "two", c: true, d: 4.0, e: "five" }.freeze
  dict = _dict_cons(_dict_cons(_dict_cons(_dict_cons(_dict_cons(DICT_NIL)))))
  _keys(dict, rec)
end
