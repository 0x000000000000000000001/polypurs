# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  xs_all = Array.new(size) { |i| ((i + 1) * 73 + 19) % 199 }.freeze

  ->(count) {
    xs = count == xs_all.length ? xs_all : xs_all[0, count]
    sorted_xs = xs.sort
    groups = sorted_xs.chunk(&:itself).map { |k, g| [k, g.freeze].freeze }.freeze
    groups.reduce(0) { |acc, grp| (acc * 31 + grp[0] * grp[1].length) % 1000003 }
  }
end
