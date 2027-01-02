# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size : 0
  nums = Array.new(n0, 0.0)
  i = 0
  while i < n0
    r = i & 3
    nums[i] = if r == 0
                (i % 97) + 0.25
              elsif r == 1
                -((i % 53) + 1 + 0.5)
              elsif r == 2
                ((i % 89) + 1).to_f
              else
                (i % 41) + 0.75
              end
    i += 1
  end

  ->(count) {
    acc = 0
    j = 0
    while j < count
      s = nums[j].to_s
      acc += !s.include?(".") && !s.include?("e") && !s.include?("E") ? s.length + 2 : s.length
      j += 1
    end
    acc
  }
end
