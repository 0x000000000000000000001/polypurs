#!/usr/bin/env ruby
# frozen_string_literal: true
# FP-style and imperative Ruby FFI kernels for Array Indexing diagnostic.

require "json"

mode = ARGV[0] || "ffi"
accesses = ARGV[1] ? ARGV[1].to_i : (1 << 23)
batches = ARGV[2] ? ARGV[2].to_i : 10
seed = ARGV[3] ? ARGV[3].to_i : 5

if !%w[ffi fficc].include?(mode) || accesses < 16384 || accesses > (1 << 23) || batches < 3 || seed < 0 || seed > 1000
  warn "invalid mode, accesses, batches or seed"
  exit 1
end

def i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def boxed_reads_ffi(source, size, count, start)
  unsafe_index = ->(arr) { ->(i) { arr[i] } }
  next_index = ->(sz) { ->(i) { i + 1 == sz ? 0 : i + 1 } }
  add_int = ->(a) { ->(b) { ((a + b + 0x80000000) & 0xFFFFFFFF) - 0x80000000 } }
  read = unsafe_index.call(source)
  adv = next_index.call(size)
  rem = count
  idx = start
  acc = 0
  while rem != 0
    acc = add_int.call(acc).call(read.call(idx))
    idx = adv.call(idx)
    rem = add_int.call(rem).call(-1)
  end
  acc
end

def boxed_reads_fficc(source, size, count, start)
  acc = 0
  idx = start
  rem = count
  while rem > 0
    acc += source[idx]
    idx += 1
    idx = 0 if idx == size
    rem -= 1
  end
  i32(acc)
end

sink = 0
[16, 1024, 16384].each do |size|
  source = Array.new(size) { |i| ((i * 17 + seed * 31) % 251) + 1 }
  sum_all = source.sum
  start = seed % size
  rem = accesses % size
  rem_sum = (0...rem).sum { |i| source[(start + i) % size] }
  expected = sum_all * (accesses / size) + rem_sum

  3.times do
    sink = mode == "ffi" ? boxed_reads_ffi(source, size, accesses, start) : boxed_reads_fficc(source, size, accesses, start)
    if sink != expected
      raise RuntimeError, "warmup checksum mismatch: got #{sink}, expected #{expected}"
    end
  end
  ns = []
  batches.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    sink = mode == "ffi" ? boxed_reads_ffi(source, size, accesses, start) : boxed_reads_fficc(source, size, accesses, start)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    if sink != expected || dt <= 0
      raise RuntimeError, "checksum mismatch: got #{sink}, expected #{expected}"
    end
    ns << (dt.to_f / accesses)
  end
  puts JSON.generate({
    "mode" => mode,
    "size" => size,
    "accesses" => accesses,
    "seed" => seed,
    "ns_per_access" => ns,
    "checksum" => sink,
  })
end
