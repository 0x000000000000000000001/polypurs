# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Ref = Struct.new(:v)
Env = Data.define(:mul, :bias, :mask, :ref)

def _step_app(env, s, i)
  cur = ((s * env.mul) + env.bias + i) & env.mask
  env.ref.v = (env.ref.v + cur) & env.mask if (i % 4) == 0
  cur
end

def makeAction(_size)
  lambda do |count|
    ref = Ref.new(7)
    env = Env.new(1103515245, 12345, 1048575, ref)
    st = (0...count).reduce(1) { |s, i| _step_app(env, s, i) }
    (st + ref.v) & env.mask
  end
end
