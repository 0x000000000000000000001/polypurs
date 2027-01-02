# frozen_string_literal: true

require "digest"
require "json"

def _canonical(value)
  case value
  when TrueClass, FalseClass, NilClass, String, Integer
    value
  when Float
    if value.finite? && value == value.to_i && value.abs < 1e16
      value.to_i
    else
      value
    end
  when Array
    value.map { |v| _canonical(v) }
  when Hash
    out = {}
    value.keys.sort.each { |k| out[k] = _canonical(value[k]) }
    out
  else
    value
  end
end

def _hash_val(value)
  s = JSON.generate(_canonical(value), max_nesting: false)
  s = s.gsub("<") { '\u003c' }.gsub(">") { '\u003e' }.gsub("&") { '\u0026' }
       .gsub("\u2028") { '\u2028' }.gsub("\u2029") { '\u2029' }
  Digest::SHA256.hexdigest(s.encode("UTF-8"))
end

@sink = nil

def drive(parse, decode, decodeText, encode, fingerprint)
  files = JSON.parse(File.read(ENV.fetch("DIAG_CORPUS"), encoding: "UTF-8"), max_nesting: false)
  texts = files.map { |x| x["contents"] }
  parsed = texts.map { |t| parse.call(t) }
  expected_json = texts.map { |t| _hash_val(JSON.parse(t, max_nesting: false)) }
  expected_ast = parsed.map { |p| _hash_val(JSON.parse(fingerprint.call(decode.call(p)), max_nesting: false)) }

  phases = {}
  %w[parse decode combined].each do |phase|
    samples = []
    7.times do |p_idx|
      n_t = texts.length
      results = Array.new(n_t)
      start = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
      i = 0
      while i < n_t
        result = if phase == "parse"
                   parse.call(texts[i])
                 elsif phase == "decode"
                   decode.call(parsed[i])
                 else
                   decodeText.call(texts[i])
                 end
        results[i] = result
        @sink = result
        i += 1
      end
      elapsed = (Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - start) / 1000.0
      fps = results.map do |x|
        json_str = phase == "parse" ? encode.call(x) : fingerprint.call(x)
        _hash_val(JSON.parse(json_str, max_nesting: false))
      end
      exp = phase == "parse" ? expected_json : expected_ast
      raise RuntimeError, "Unstable #{phase} output" if fps != exp
      samples << { "time_us" => elapsed } if p_idx >= 2
    end
    phases[phase] = { "samples" => samples, "time_us" => samples.map { |s| s["time_us"] }.min }
  end

  puts JSON.generate({
    "backend" => "ruby",
    "modules" => files.length,
    "fingerprints" => expected_ast,
    "json_fingerprints" => expected_json,
    "phases" => phases,
    "ruby" => RUBY_VERSION,
  })
end
