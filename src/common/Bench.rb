# frozen_string_literal: true

BENCH_CLOCK = defined?(Process::CLOCK_MONOTONIC_RAW) ? Process::CLOCK_MONOTONIC_RAW : Process::CLOCK_MONOTONIC
@last_result = 0

def benchNow
  Process.clock_gettime(BENCH_CLOCK, :nanosecond) / 1000.0
end

def opaque(a)
  a
end

def formatNumber(n)
  format("%.6f", n.to_f)
end

def measureBatch(iterations, expected, act)
  result = 0
  start = Process.clock_gettime(BENCH_CLOCK, :nanosecond)
  i = 0
  while i < iterations
    result = act.call
    @last_result = result
    i += 1
  end
  elapsed = (Process.clock_gettime(BENCH_CLOCK, :nanosecond) - start) / 1000.0
  if result != expected
    raise RuntimeError, "Unstable benchmark result: expected #{expected}, got #{result}"
  end
  elapsed / iterations
end
