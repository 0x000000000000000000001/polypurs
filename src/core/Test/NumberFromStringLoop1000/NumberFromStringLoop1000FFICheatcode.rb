# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size : 0
  samples = Array.new(n0)
  i = 0
  while i < n0
    r = i & 3
    samples[i] = if r == 0
                   "#{i % 97}.25"
                 elsif r == 1
                   "-#{(i % 53) + 1}.5"
                 elsif r == 2
                   "#{(i % 9) + 1}.5e2"
                 else
                   "badnum#{i}"
                 end
    i += 1
  end

  ->(count) {
    total = 0.0
    j = 0
    while j < count
      v = Float(samples[j], exception: false)
      total += v && v.finite? ? v : -1.0
      j += 1
    end
    (total * 100.0).floor
  }
end
