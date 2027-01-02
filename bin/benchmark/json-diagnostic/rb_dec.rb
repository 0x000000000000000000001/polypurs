# frozen_string_literal: true

# FP-style and imperative Ruby FFI benchmarks for JSON Decoding diagnostic.
require "json"
require "digest"

mode = ARGV[0] || "ffi"
unless mode == "ffi" || mode == "fficc"
  warn "Usage: ruby --yjit rb_dec.rb <ffi|fficc>"
  exit 1
end

def canonical(value)
  if value.is_a?(Float) && value.finite? && value == value.to_i && value.abs < 1e16
    return value.to_i
  end
  if value.is_a?(Array)
    return value.map { |item| canonical(item) }
  end
  if value.is_a?(Hash)
    out = {}
    value.keys.sort.each { |k| out[k] = canonical(value[k]) }
    return out
  end
  value
end

def hash_obj(value)
  s = JSON.generate(canonical(value), max_nesting: false)
  s = s.gsub("<") { '\u003c' }
       .gsub(">") { '\u003e' }
       .gsub("&") { '\u0026' }
       .gsub("\u2028") { '\u2028' }
       .gsub("\u2029") { '\u2029' }
  Digest::SHA256.hexdigest(s)
end

def parse_json(text)
  JSON.parse(text, max_nesting: false)
end

def is_int32(v)
  if v.is_a?(Integer)
    v >= -2147483648 && v <= 2147483647
  elsif v.is_a?(Float)
    v.finite? && v.floor == v && v >= -2147483648.0 && v <= 2147483647.0
  else
    false
  end
end

def is_num(v)
  if v.is_a?(Integer)
    true
  elsif v.is_a?(Float)
    v.finite?
  else
    false
  end
end

# --- FP-style Ruby FFI: Either combinators, immutable hashes, functional helpers ---
def ok(value)
  [true, value]
end

def err(msg)
  [false, msg]
end

def bind(r, f)
  r[0] ? f.call(r[1]) : r
end

def map_res(r, f)
  r[0] ? [true, f.call(r[1])] : r
end

def traverse_arr(xs, f)
  return err("Array") unless xs.is_a?(Array)
  out = []
  xs.each do |item|
    r = f.call(item)
    return r unless r[0]
    out << r[1]
  end
  ok(out)
end

def req_field(o, k, f)
  o.key?(k) ? f.call(o[k]) : err("Missing " + k)
end

def opt_field(o, k, f)
  return ok(nil) if !o.key?(k) || o[k].nil?
  f.call(o[k])
end

D_STR = ->(v) { v.is_a?(String) ? ok(v) : err("String") }
D_NUM = ->(v) { is_num(v) ? ok(v) : err("Number") }
D_BOOL = ->(v) { (v == true || v == false) ? ok(v) : err("Boolean") }
D_INT = ->(v) { is_int32(v) ? ok(v.to_i) : err("Int") }

D_PROFILE_FP = ->(v) do
  return err("Object") unless v.is_a?(Hash)
  bind(req_field(v, "city", D_STR), ->(city) {
    bind(opt_field(v, "note", D_STR), ->(note) {
      map_res(req_field(v, "scores", ->(xs) { traverse_arr(xs, D_NUM) }), ->(scores) {
        { "city" => city, "note" => note, "scores" => scores }
      })
    })
  })
end

D_USER_FP = ->(v) do
  return err("Object") unless v.is_a?(Hash)
  bind(req_field(v, "id", D_INT), ->(uid) {
    bind(req_field(v, "name", D_STR), ->(name) {
      bind(req_field(v, "active", D_BOOL), ->(active) {
        bind(opt_field(v, "profile", D_PROFILE_FP), ->(profile) {
          map_res(req_field(v, "tags", ->(xs) { traverse_arr(xs, D_STR) }), ->(tags) {
            { "id" => uid, "name" => name, "active" => active, "profile" => profile, "tags" => tags }
          })
        })
      })
    })
  })
end

D_ITEM_FP = ->(v) do
  return err("Object") unless v.is_a?(Hash)
  bind(req_field(v, "sku", D_STR), ->(sku) {
    bind(req_field(v, "quantity", D_INT), ->(quantity) {
      map_res(req_field(v, "price", D_NUM), ->(price) {
        { "sku" => sku, "quantity" => quantity, "price" => price }
      })
    })
  })
end

D_EVENT_FP = ->(v) do
  return err("Object") unless v.is_a?(Hash)
  bind(req_field(v, "tag", D_STR), ->(tag) {
    if tag == "view"
      bind(req_field(v, "path", D_STR), ->(path) {
        map_res(opt_field(v, "duration", D_INT), ->(duration) {
          { "tag" => "view", "path" => path, "duration" => duration }
        })
      })
    elsif tag == "purchase"
      bind(req_field(v, "orderId", D_INT), ->(order_id) {
        map_res(req_field(v, "items", ->(xs) { traverse_arr(xs, D_ITEM_FP) }), ->(items) {
          { "tag" => "purchase", "orderId" => order_id, "items" => items }
        })
      })
    else
      err("Event tag")
    end
  })
end

def decode_payload_fp(v)
  return nil unless v.is_a?(Hash)
  r = bind(req_field(v, "version", D_INT), ->(version) {
    bind(opt_field(v, "next", D_STR), ->(nxt) {
      bind(req_field(v, "users", ->(xs) { traverse_arr(xs, D_USER_FP) }), ->(users) {
        map_res(req_field(v, "events", ->(xs) { traverse_arr(xs, D_EVENT_FP) }), ->(events) {
          { "version" => version, "next" => nxt, "users" => users, "events" => events }
        })
      })
    })
  })
  r[0] ? r[1] : nil
end

# --- Imperative Ruby FFI: direct loops & direct field checks ---
def decode_payload_imp(v)
  return nil unless v.is_a?(Hash)
  ver_raw = v["version"]
  return nil unless v.key?("version") && is_int32(ver_raw)
  version = ver_raw.to_i
  nxt = nil
  if v.key?("next") && !v["next"].nil?
    nv = v["next"]
    return nil unless nv.is_a?(String)
    nxt = nv
  end
  raw_users = v["users"]
  return nil unless raw_users.is_a?(Array)
  users = []
  ui = 0
  un = raw_users.length
  while ui < un
    u = raw_users[ui]
    ui += 1
    return nil unless u.is_a?(Hash)
    uid = u["id"]
    return nil unless u.key?("id") && is_int32(uid)
    uname = u["name"]
    return nil unless u.key?("name") && uname.is_a?(String)
    uact = u["active"]
    return nil unless u.key?("active") && (uact == true || uact == false)
    profile = nil
    if u.key?("profile") && !u["profile"].nil?
      p = u["profile"]
      return nil unless p.is_a?(Hash) && p.key?("city") && p["city"].is_a?(String)
      note = nil
      if p.key?("note") && !p["note"].nil?
        return nil unless p["note"].is_a?(String)
        note = p["note"]
      end
      raw_scores = p["scores"]
      return nil unless raw_scores.is_a?(Array)
      scores = []
      si = 0
      sn = raw_scores.length
      while si < sn
        s = raw_scores[si]
        si += 1
        return nil unless is_num(s)
        scores << s
      end
      profile = { "city" => p["city"], "note" => note, "scores" => scores }
    end
    raw_tags = u["tags"]
    return nil unless raw_tags.is_a?(Array)
    tags = []
    ti = 0
    tn = raw_tags.length
    while ti < tn
      t = raw_tags[ti]
      ti += 1
      return nil unless t.is_a?(String)
      tags << t
    end
    users << { "id" => uid.to_i, "name" => uname, "active" => uact, "profile" => profile, "tags" => tags }
  end
  raw_events = v["events"]
  return nil unless raw_events.is_a?(Array)
  events = []
  ei = 0
  en = raw_events.length
  while ei < en
    e = raw_events[ei]
    ei += 1
    return nil unless e.is_a?(Hash) && e.key?("tag") && e["tag"].is_a?(String)
    tag = e["tag"]
    if tag == "view"
      return nil unless e.key?("path") && e["path"].is_a?(String)
      duration = nil
      if e.key?("duration") && !e["duration"].nil?
        return nil unless is_int32(e["duration"])
        duration = e["duration"].to_i
      end
      events << { "tag" => "view", "path" => e["path"], "duration" => duration }
    elsif tag == "purchase"
      oid = e["orderId"]
      return nil unless e.key?("orderId") && is_int32(oid)
      raw_items = e["items"]
      return nil unless raw_items.is_a?(Array)
      items = []
      ii = 0
      in_ = raw_items.length
      while ii < in_
        it = raw_items[ii]
        ii += 1
        return nil unless it.is_a?(Hash)
        return nil unless it.key?("sku") && it["sku"].is_a?(String)
        return nil unless it.key?("quantity") && is_int32(it["quantity"])
        return nil unless it.key?("price") && is_num(it["price"])
        items << { "sku" => it["sku"], "quantity" => it["quantity"].to_i, "price" => it["price"] }
      end
      events << { "tag" => "purchase", "orderId" => oid.to_i, "items" => items }
    else
      return nil
    end
  end
  { "version" => version, "next" => nxt, "users" => users, "events" => events }
end

def decode_for_mode(mode, j)
  mode == "ffi" ? decode_payload_fp(j) : decode_payload_imp(j)
end

def decode_text(mode, txt)
  j = parse_json(txt)
  decode_for_mode(mode, j)
rescue StandardError
  nil
end

def fp_of(val)
  val.nil? ? "" : hash_obj({ "value" => val })
end

corpus_path = ENV["DIAG_CORPUS"]
raise "DIAG_CORPUS is required" if corpus_path.nil? || corpus_path.empty?

files = JSON.parse(File.read(corpus_path, encoding: "UTF-8"), max_nesting: false)
texts = []
names = []
indices = []
parsed = []
expected_json = []
expected_ast = []

files.each_with_index do |f, i|
  texts << f["contents"]
  names << f["name"]
  indices << i if f["benchmark"]
  p = parse_json(f["contents"])
  parsed << p
  expected_json << hash_obj(p)
  expected_ast << fp_of(decode_for_mode(mode, p))
end

_sink = nil
phases = {}
%w[parse decode combined].each do |phase|
  samples = []
  7.times do |p_idx|
    results = Array.new(indices.length)
    start = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    slot = 0
    while slot < indices.length
      idx = indices[slot]
      r = if phase == "parse"
            parse_json(texts[idx])
          elsif phase == "decode"
            decode_for_mode(mode, parsed[idx])
          else
            decode_text(mode, texts[idx])
          end
      results[slot] = r
      _sink = r
      slot += 1
    end
    elapsed = (Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - start) / 1000.0
    fps = indices.each_index.map { |s| phase == "parse" ? hash_obj(results[s]) : fp_of(results[s]) }
    exp = indices.map { |idx| phase == "parse" ? expected_json[idx] : expected_ast[idx] }
    raise "Unstable #{phase}" unless fps == exp
    samples << { "time_us" => elapsed } if p_idx >= 2
  end
  phases[phase] = { "samples" => samples, "time_us" => samples.map { |s| s["time_us"] }.min }
end

puts JSON.generate({
  "backend" => "ruby-" + mode,
  "modules" => files.length,
  "timed_cases" => indices.length,
  "names" => names,
  "fingerprints" => expected_ast,
  "json_fingerprints" => expected_json,
  "phases" => phases,
  "ruby" => RUBY_VERSION
})
