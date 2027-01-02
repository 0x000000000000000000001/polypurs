# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

Stage = Data.define(:a, :b, :c)

def _make_stage(cfg)
  a = cfg.a
  b = cfg.b
  c = cfg.c
  ->(x) { ((x * a + b) ^ c) & 1_048_575 }
end

def _compose(acc, cfg)
  f = _make_stage(cfg)
  ->(x) { f.call(acc.call(x)) }
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  stages = Array.new(n0) do |i|
    Stage.new((i * 7 + 3) % 19 + 1, (i * 13 + 5) % 97, (i * 29 + 11) % 251)
  end.freeze

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    seq = lim == n0 ? stages : stages[0, lim]
    pipeline = seq.reduce(->(x) { x }) { |acc, cfg| _compose(acc, cfg) }
    10.downto(1).reduce(7) { |acc, k| (acc + pipeline.call(acc + k)) % MOD }
  }
end
