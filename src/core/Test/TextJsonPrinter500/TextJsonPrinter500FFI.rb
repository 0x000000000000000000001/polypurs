# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

JVal = Data.define(:tag, :b, :n, :s, :xs, :kvs)

EMPTY_ARR = [].freeze
JNULL = JVal.new(0, false, 0, "", EMPTY_ARR, EMPTY_ARR)

def _jbool(b)
  JVal.new(1, b, 0, "", EMPTY_ARR, EMPTY_ARR)
end

def _jnum(n)
  JVal.new(2, false, n, "", EMPTY_ARR, EMPTY_ARR)
end

def _jstr(s)
  JVal.new(3, false, 0, s, EMPTY_ARR, EMPTY_ARR)
end

def _jarr(xs)
  JVal.new(4, false, 0, "", xs, EMPTY_ARR)
end

def _jobj(kvs)
  JVal.new(5, false, 0, "", EMPTY_ARR, kvs)
end

def _escape_char(c)
  return "\\\"" if c == "\""
  return "\\\\" if c == "\\"
  return "\\n" if c == "\n"

  c
end

def _escape_str(s)
  "\"#{s.each_char.map { |c| _escape_char(c) }.join}\""
end

def _print_json(j)
  tag = j.tag
  return "null" if tag == 0
  return j.b ? "true" : "false" if tag == 1
  return j.n.to_s if tag == 2
  return _escape_str(j.s) if tag == 3
  return "[#{j.xs.map { |x| _print_json(x) }.join(",")}]" if tag == 4

  "{#{j.kvs.map { |(k, v)| "#{_escape_str(k)}:#{_print_json(v)}" }.join(",")}}"
end

def _mk_item(i)
  name = ((i % 7) == 0 ? "item_#{i}\\\"ok" : "item_#{i}").freeze
  third = (i % 4) == 0 ? JNULL : _jstr("std")
  _jobj(
    [
      ["id", _jnum(i)].freeze,
      ["name", _jstr(name)].freeze,
      ["active", _jbool((i % 2) == 0)].freeze,
      [
        "tags",
        _jarr(
          [
            _jnum(i % 5),
            _jnum((i * 3) % 11),
            third
          ].freeze
        )
      ].freeze
    ].freeze
  )
end

def _hash_str(s)
  s.each_codepoint.reduce(0) { |acc, cp| (acc * 31 + cp) % 1000003 }
end

def makeAction(size)
  items = Array.new(size) { |i| _mk_item(i) }.freeze
  doc = _jarr(items)

  ->(count) do
    d = count == items.length ? doc : _jarr(items.take(count).freeze)
    out = _print_json(d)
    (out.length * 17 + _hash_str(out)) % 1000003
  end
end
