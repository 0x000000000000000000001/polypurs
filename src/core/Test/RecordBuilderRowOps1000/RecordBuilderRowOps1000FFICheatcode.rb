# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  base_a = 10
  base_b = "alpha"
  base_c = 99
  ->(count) do
    acc = 0
    i = 0
    while i < count
      built = { a: base_a + i, b: base_b, count: base_c, extra: i * 3 + 1, tag: "v1" }
      exp = { a: base_a + i, b: base_b, count: base_c, extra: i * 3 + 1, tag: "v1" }
      eq = (
        built[:a] == exp[:a] &&
        built[:b] == exp[:b] &&
        built[:count] == exp[:count] &&
        built[:extra] == exp[:extra] &&
        built[:tag] == exp[:tag]
      ) ? 1 : 0
      acc = (acc + built[:a] + built[:extra] + eq) % 1_000_003
      i += 1
    end
    acc
  end
end
