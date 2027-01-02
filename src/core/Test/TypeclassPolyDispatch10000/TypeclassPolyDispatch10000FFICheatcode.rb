# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  ints = Array.new(size) { |i| (i * 13 + 5) % 97 }.freeze
  nums = Array.new(size) { |i| ((i % 2) == 0 ? 1.5 : 0.5) + ((i % 5) == 0 ? 2.0 : 0.25) }.freeze
  px = Array.new(size) { |i| i % 53 }.freeze
  py = Array.new(size) { |i| (i * 7) % 41 }.freeze

  lambda do |count|
    s1 = 0
    s2 = 0.0
    s3 = 0
    sx = 0
    sy = 0
    i = 0
    while i < count
      v = ints[i]
      s1 += v
      s2 += nums[i]
      s3 += v
      sx = (sx + px[i]) % 1000003
      sy = (sy + py[i]) % 1000003
      i += 1
    end
    ((s1 % 1000003) + (s2.floor % 1000003) + (s3 % 1000003) + ((sx + sy) % 1000003)) % 1000003
  end
end
