# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  ops = Array.new(size) { |i| (i * 37 + 13) % 997 }.freeze

  lambda do |count|
    r0 = 42
    r1 = 43
    acc = 0
    i = 0
    while i < count
      op = ops[i]
      kind = op % 5
      if kind == 0
        nr0 = (r0 + op * 3 + 7) % 1000003
        acc = (acc + r0) % 1000003
        r0 = nr0
      elsif kind == 1
        nr1 = (r1 + r0 + 11) % 1000003
        acc = (acc + r1) % 1000003
        r1 = nr1
      elsif kind == 2
        r0 = (r0 * 3 + r1 + 1) % 1000003
      elsif kind == 3
        acc = (acc + ((op % 15) == 3 ? 17 : op)) % 1000003
      else
        acc = (acc + r0 + r1) % 1000003
        tmp = r0
        r0 = r1
        r1 = tmp
      end
      i += 1
    end
    (acc + r0 * 7 + r1 * 13) % 1000003
  end
end
