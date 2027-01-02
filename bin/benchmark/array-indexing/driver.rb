#!/usr/bin/env ruby
# frozen_string_literal: true
# Timing/input harness only: both indexed-read loops come from ArrayIndexing.purs.

require "json"
require_relative "output/_ps/runtime"
require_relative "output/_ps/m_Test__ArrayIndexing"

accesses = ARGV[0] ? ARGV[0].to_i : (1 << 23)
batches = ARGV[1] ? ARGV[1].to_i : 10
seed = ARGV[2] ? ARGV[2].to_i : 5

if accesses < 16384 || accesses > (1 << 23) || batches < 3 || seed < 0 || seed > 1000
  warn "invalid accesses, batches or seed"
  exit 1
end

native_fn = if PS_Test__ArrayIndexing.respond_to?(:nativeReads_u)
              ->(s, sz, cnt, st) { PS_Test__ArrayIndexing.nativeReads_u(s, sz, cnt, st) }
            else
              ->(s, sz, cnt, st) { PS_Test__ArrayIndexing::V_nativeReads.call(s).call(sz).call(cnt).call(st) }
            end

boxed_fn = if PS_Test__ArrayIndexing.respond_to?(:boxedReads_u)
             ->(s, sz, cnt, st) { PS_Test__ArrayIndexing.boxedReads_u(s, sz, cnt, st) }
           else
             ->(s, sz, cnt, st) { PS_Test__ArrayIndexing::V_boxedReads.call(s).call(sz).call(cnt).call(st) }
           end

sink = 0
[16, 1024, 16384].each do |size|
  source = Array.new(size) { |i| ((i * 17 + seed * 31) % 251) + 1 }
  sum_all = source.sum
  start = seed % size
  rem = accesses % size
  rem_sum = (0...rem).sum { |i| source[(start + i) % size] }
  expected = sum_all * (accesses / size) + rem_sum

  [["native", native_fn], ["boxed", boxed_fn]].each do |representation, kernel|
    3.times do
      sink = kernel.call(source, size, accesses, start)
      if sink != expected
        raise RuntimeError, "warm-up checksum mismatch: got #{sink}, expected #{expected}"
      end
    end
    nanoseconds = []
    batches.times do
      t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
      sink = kernel.call(source, size, accesses, start)
      elapsed = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
      if sink != expected || elapsed <= 0
        raise RuntimeError, "invalid measured result: got #{sink}, expected #{expected}"
      end
      nanoseconds << (elapsed.to_f / accesses)
    end
    puts JSON.generate({
      "runtime" => "ruby",
      "representation" => representation,
      "size" => size,
      "accesses" => accesses,
      "seed" => seed,
      "checksum" => sink,
      "warmups" => 3,
      "ns_per_access" => nanoseconds,
      "bytes_per_access" => nil,
    })
  end
end
