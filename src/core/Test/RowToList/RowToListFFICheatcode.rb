# frozen_string_literal: true

# Imperative native Ruby implementation (direct key count on record).

def runRowToListFFICheatcode(_limit)
  rec = { a: 1, b: "two", c: true, d: 4.0, e: "five" }
  rec.length
end
