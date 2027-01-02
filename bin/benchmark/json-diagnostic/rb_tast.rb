# frozen_string_literal: true

# FP-style and imperative Ruby FFI benchmarks for JSON to Typed AST diagnostic.
require "json"
require "digest"

mode = ARGV[0] || "ffi"
unless mode == "ffi" || mode == "fficc"
  warn "Usage: ruby --yjit rb_tast.rb <ffi|fficc>"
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

def hash_val(value)
  s = JSON.generate(canonical(value), max_nesting: false)
  s = s.gsub("<") { '\u003c' }
       .gsub(">") { '\u003e' }
       .gsub("&") { '\u0026' }
       .gsub("\u2028") { '\u2028' }
       .gsub("\u2029") { '\u2029' }
  Digest::SHA256.hexdigest(s)
end

def decode_str_lit(v)
  return v if v.is_a?(String)
  if v.is_a?(Array)
    return v.map { |cp| cp.to_i.chr(Encoding::UTF_8) }.join
  end
  raise "StringLiteral"
end

def decode_str_tt(v)
  return v if v.is_a?(String)
  if v.is_a?(Array)
    return v.map { |u| u.to_i.chr(Encoding::UTF_8) }.join
  end
  raise "StrTT"
end

def decode_int(v)
  if v.is_a?(Float)
    raise "Int" unless v.finite? && v.floor == v
    v = v.to_i
  elsif !v.is_a?(Integer)
    raise "Int"
  end
  return -2147483648 if v == 2147483648
  raise "Int" if v < -2147483648 || v > 2147483647
  v
end

STATIC_TYPES = {
  "Int" => true, "Number" => true, "String" => true,
  "Char" => true, "Boolean" => true, "Unit" => true, "Any" => true
}.freeze

def parse_type_ref(j)
  if j.is_a?(String)
    return { "k" => "Static", "v" => { "k" => j } }
  end
  if j.is_a?(Hash)
    if !j.key?("type") && j.key?("TypeVar")
      return { "k" => "Static", "v" => { "k" => "TypeVar", "v" => decode_str_tt(j["TypeVar"]) } }
    end
    t = j["type"]
    return { "k" => "Static", "v" => { "k" => t } } if STATIC_TYPES[t]
    return { "k" => "Static", "v" => { "k" => "TypeVar", "v" => decode_str_tt(j["name"]) } } if t == "TypeVar"
    return { "k" => "Static", "v" => { "k" => "TypeLevelString", "v" => decode_str_tt(j["value"]) } } if t == "TypeLevelString"
    if t == "Adt"
      fqn = j["fqn"]
      return { "k" => "Adt", "name" => fqn.join("."), "fqn" => fqn, "args" => j["args"] }
    end
    return { "k" => "TypeApp", "ctor" => j["constructor"], "args" => j["args"] } if t == "TypeApp"
    return { "k" => "Func", "args" => j["args"], "ret" => j["ret"] } if t == "Func"
    return { "k" => "Array", "el" => j["element"] } if t == "Array"
    return { "k" => "Record", "row" => j["row"] } if t == "Record"
    if t == "Row"
      fields = j["fields"].map { |f| { "label" => decode_str_tt(f["label"]), "typeId" => f["type"] } }
      return { "k" => "Row", "fields" => fields, "tail" => j["tail"] }
    end
    return { "k" => "ForAll", "vars" => j["vars"], "body" => j["body"] } if t == "ForAll"
    if t == "ConstrainedType"
      cs = j["constraints"].map { |c| { "fqn" => c["fqn"], "args" => c["args"] } }
      return { "k" => "Constrained", "cs" => cs, "body" => j["body"] }
    end
  end
  raise "Bad typeRef"
end

def resolve_type_table(raw)
  n = raw.length
  refs = raw.map { |x| parse_type_ref(x) }
  res = Array.new(n)
  pending = (0...n).to_a

  get_id = lambda do |force, idx|
    v = (idx >= 0 && idx < n) ? res[idx] : nil
    return v unless v.nil?
    force ? { "k" => "Any" } : nil
  end

  get_args = lambda do |force, ids|
    out = []
    i = 0
    while i < ids.length
      v = get_id.call(force, ids[i])
      return nil if v.nil?
      out << v
      i += 1
    end
    out
  end

  resolve_one = lambda do |force, r|
    k = r["k"]
    return r["v"] if k == "Static"
    if k == "Adt"
      a = get_args.call(force, r["args"])
      return a.nil? ? nil : { "k" => "ADT", "name" => r["name"], "fqn" => r["fqn"], "args" => a }
    end
    if k == "TypeApp"
      c = get_id.call(force, r["ctor"])
      return nil if c.nil?
      a = get_args.call(force, r["args"])
      return a.nil? ? nil : { "k" => "TypeApp", "base" => c, "args" => a }
    end
    if k == "Func"
      a = get_args.call(force, r["args"])
      ret = get_id.call(force, r["ret"])
      return (!a.nil? && !ret.nil?) ? { "k" => "Func", "args" => a, "ret" => ret } : nil
    end
    if k == "Array"
      e = get_id.call(force, r["el"])
      return e.nil? ? nil : { "k" => "Array", "el" => e }
    end
    if k == "Record"
      row = get_id.call(force, r["row"])
      return row.nil? ? nil : { "k" => "Record", "row" => row }
    end
    if k == "Row"
      fs = []
      r["fields"].each do |f|
        t = get_id.call(force, f["typeId"])
        return nil if t.nil?
        fs << [f["label"], t]
      end
      return { "k" => "Row", "fields" => fs, "tail" => nil } if r["tail"].nil?
      tl = get_id.call(force, r["tail"])
      return tl.nil? ? nil : { "k" => "Row", "fields" => fs, "tail" => tl }
    end
    if k == "ForAll"
      b = get_id.call(force, r["body"])
      return b.nil? ? nil : { "k" => "ForAll", "vars" => r["vars"], "body" => b }
    end
    if k == "Constrained"
      cs = []
      r["cs"].each do |c|
        a = get_args.call(force, c["args"])
        return nil if a.nil?
        cs << [c["fqn"], a]
      end
      b = get_id.call(force, r["body"])
      return b.nil? ? nil : { "k" => "ConstrainedType", "cs" => cs, "body" => b }
    end
    nil
  end

  settle = lambda do
    loop do
      nxt = []
      pending.each do |ix|
        v = resolve_one.call(false, refs[ix])
        if v.nil?
          nxt << ix
        else
          res[ix] = v
        end
      end
      break if nxt.length == pending.length
      pending = nxt
    end
  end

  settle.call
  until pending.empty?
    ix = pending.shift
    res[ix] = resolve_one.call(true, refs[ix])
    settle.call
  end
  res
end

EMPTY_SPAN = {
  "path" => "<internal>",
  "start" => { "line" => 0, "column" => 0 },
  "end" => { "line" => 0, "column" => 0 }
}.freeze

def decode_usage(mod_name, obj)
  bu = nil
  u_bu = obj["bindingUsage"]
  unless u_bu.nil?
    bid = decode_int(u_bu["bindingId"])
    mu = nil
    mv = u_bu["maxUses"]
    unless mv.nil?
      raise "maxUses" if (mv == true || mv == false) || (mv.is_a?(Float) && (!mv.finite? || mv.floor != mv)) || mv < 0
      mu = mv <= 2147483647 ? mv.to_i : nil
    end
    bu = { "binding" => { "modName" => mod_name, "id" => bid }, "maxUses" => mu, "esc" => u_bu["hasEscapingUseContext"] }
  end
  vu = nil
  u_vu = obj["variableUse"]
  unless u_vu.nil?
    bid = decode_int(u_vu["bindingId"])
    llu = u_vu["lastLocalUse"]
    raise "lastLocalUse" if !llu.nil? && llu != true
    vu = { "binding" => { "modName" => mod_name, "id" => bid }, "lastLocalUse" => llu }
  end
  (bu.nil? && vu.nil?) ? nil : { "bu" => bu, "vu" => vu }
end

def decode_meta(m)
  return nil if m.nil?
  mt = m["metaType"]
  return { "k" => "IsConstructor", "ct" => m["constructorType"], "ids" => m["identifiers"] } if mt == "IsConstructor"
  { "k" => mt }
end

def decode_ann(mod_name, tt, obj, with_usage)
  meta = decode_meta(obj["meta"])
  tid = obj["type"]
  ty = (!tid.nil? && tid >= 0 && tid < tt.length) ? tt[tid] : nil
  usage = with_usage ? decode_usage(mod_name, obj) : nil
  { "span" => EMPTY_SPAN, "meta" => meta, "type" => ty, "usage" => usage }
end

# --- FP-style Ruby decoder (map, nested procs) ---
def decode_module_fp(obj)
  tt = obj["typeTable"].nil? ? [] : resolve_type_table(obj["typeTable"])
  name = obj["moduleName"].join(".")
  path = obj["modulePath"]
  sp = obj["sourceSpan"]
  span = {
    "path" => path,
    "start" => { "line" => sp["start"][0], "column" => sp["start"][1] },
    "end" => { "line" => sp["end"][0], "column" => sp["end"][1] }
  }
  dec_ann = ->(a) { decode_ann(name, tt, a, true) }
  dec_qual = ->(q) { { "mod" => q["moduleName"].nil? ? nil : q["moduleName"].join("."), "id" => q["identifier"] } }

  dec_lit = ->(dec, lit) do
    lt = lit["literalType"]
    return { "k" => "LitInt", "v" => decode_int(lit["value"]) } if lt == "IntLiteral"
    return { "k" => "LitNumber", "v" => lit["value"] } if lt == "NumberLiteral"
    return { "k" => "LitString", "v" => decode_str_lit(lit["value"]) } if lt == "StringLiteral"
    return { "k" => "LitChar", "v" => lit["value"] } if lt == "CharLiteral"
    return { "k" => "LitBoolean", "v" => lit["value"] } if lt == "BooleanLiteral"
    return { "k" => "LitArray", "v" => lit["value"].map { |x| dec.call(x) } } if lt == "ArrayLiteral"
    return { "k" => "LitRecord", "v" => lit["value"].map { |kv| [decode_str_lit(kv[0]), dec.call(kv[1])] } } if lt == "ObjectLiteral"
    raise "Bad literal"
  end

  dec_binder = nil
  dec_binder = ->(b) do
    ann = dec_ann.call(b["annotation"])
    bt = b["binderType"]
    return { "k" => "BinderNull", "ann" => ann } if bt == "NullBinder"
    return { "k" => "BinderVar", "ann" => ann, "id" => b["identifier"] } if bt == "VarBinder"
    return { "k" => "BinderLit", "ann" => ann, "lit" => dec_lit.call(dec_binder, b["literal"]) } if bt == "LiteralBinder"
    if bt == "ConstructorBinder"
      ct = b["name"].nil? ? b["constructorName"] : b["name"]
      return {
        "k" => "BinderConstructor", "ann" => ann,
        "ty" => dec_qual.call(b["typeName"]), "ct" => dec_qual.call(ct),
        "bs" => b["binders"].map { |x| dec_binder.call(x) }
      }
    end
    return { "k" => "BinderNamed", "ann" => ann, "id" => b["identifier"], "b" => dec_binder.call(b["binder"]) } if bt == "NamedBinder"
    raise "Bad binder"
  end

  dec_expr = nil
  dec_bind = nil
  dec_binding = ->(b) { { "ann" => dec_ann.call(b["annotation"]), "id" => b["identifier"], "e" => dec_expr.call(b["expression"]) } }
  dec_bind = ->(b) do
    b["bindType"] == "NonRec" ? { "k" => "NonRec", "b" => dec_binding.call(b) } : { "k" => "Rec", "bs" => b["binds"].map { |x| dec_binding.call(x) } }
  end

  dec_expr = ->(e) do
    ann = dec_ann.call(e["annotation"])
    et = e["type"]
    return { "k" => "ExprVar", "ann" => ann, "v" => dec_qual.call(e["value"]) } if et == "Var"
    return { "k" => "ExprLit", "ann" => ann, "lit" => dec_lit.call(dec_expr, e["value"]) } if et == "Literal"
    if et == "Constructor"
      fs = e["fields"].nil? ? e["fieldNames"] : e["fields"]
      ct = e["name"].nil? ? e["constructorName"] : e["name"]
      return { "k" => "ExprConstructor", "ann" => ann, "ty" => e["typeName"], "ct" => ct, "fs" => fs.map { |f| decode_str_lit(f) } }
    end
    return { "k" => "ExprAccessor", "ann" => ann, "e" => dec_expr.call(e["expression"]), "f" => decode_str_lit(e["fieldName"]) } if et == "Accessor"
    if et == "ObjectUpdate"
      return {
        "k" => "ExprUpdate", "ann" => ann,
        "e" => dec_expr.call(e["expression"]),
        "us" => e["updates"].map { |kv| [decode_str_lit(kv[0]), dec_expr.call(kv[1])] }
      }
    end
    return { "k" => "ExprAbs", "ann" => ann, "arg" => e["argument"], "body" => dec_expr.call(e["body"]) } if et == "Abs"
    return { "k" => "ExprApp", "ann" => ann, "fn" => dec_expr.call(e["abstraction"]), "arg" => dec_expr.call(e["argument"]) } if et == "App"
    return { "k" => "ExprTypeApp", "ann" => ann, "e" => dec_expr.call(e["expression"]), "t" => tt[e["typeArgument"]] } if et == "TypeApp"
    if et == "Case"
      return {
        "k" => "ExprCase", "ann" => ann,
        "es" => e["caseExpressions"].map { |x| dec_expr.call(x) },
        "alts" => e["caseAlternatives"].map { |a|
          {
            "bs" => a["binders"].map { |x| dec_binder.call(x) },
            "g" => a["isGuarded"] ?
              { "k" => "Guarded", "gs" => a["expressions"].map { |g| { "c" => dec_expr.call(g["guard"]), "e" => dec_expr.call(g["expression"]) } } } :
              { "k" => "Unconditional", "e" => dec_expr.call(a["expression"]) }
          }
        }
      }
    end
    return { "k" => "ExprLet", "ann" => ann, "bs" => e["binds"].map { |x| dec_bind.call(x) }, "e" => dec_expr.call(e["expression"]) } if et == "Let"
    raise "Bad expr"
  end

  imports = obj["imports"].map { |im| { "ann" => dec_ann.call(im["annotation"]), "mod" => im["moduleName"].join(".") } }
  re_exports = []
  obj["reExports"].each { |mn, ids| ids.each { |ident| re_exports << { "mod" => mn.to_s, "id" => ident } } }
  data_decls = (obj["dataDecls"] || []).map do |d|
    {
      "name" => d["name"].nil? ? d["typeName"] : d["name"],
      "vars" => d["vars"].nil? ? (d["typeVars"] || []) : d["vars"],
      "ctors" => d["constructors"].map { |c|
        raw_fs = c["fields"].nil? ? c["fieldTypes"] : c["fields"]
        { "name" => c["name"].nil? ? c["constructorName"] : c["name"], "fields" => raw_fs.map { |i| tt[i] } }
      }
    }
  end
  class_decls = (obj["classDecls"] || []).map do |c|
    {
      "name" => c["name"],
      "vars" => c["vars"] || [],
      "scs" => c["superclasses"].map { |s| [s["fqn"], s["args"].map { |i| tt[i] }] },
      "ms" => c["methods"].map { |m| [m["name"], tt[m["type"]]] }
    }
  end
  decls = obj["decls"].map { |b| dec_bind.call(b) }
  f_anns = obj["foreignAnnotations"] || {}
  foreign = obj["foreign"].map { |ident| [ident, f_anns.key?(ident) ? decode_ann(name, tt, f_anns[ident], false)["type"] : nil] }.sort_by { |kv| kv[0] }
  comments = obj["comments"].map { |c| c.key?("LineComment") ? { "k" => "LineComment", "v" => c["LineComment"] } : { "k" => "BlockComment", "v" => c["BlockComment"] } }
  {
    "name" => name, "path" => path, "span" => span,
    "imports" => imports, "exports" => obj["exports"], "reExports" => re_exports,
    "dataDecls" => data_decls, "classDecls" => class_decls, "decls" => decls,
    "foreign" => foreign, "comments" => comments
  }
end

# --- Imperative Ruby decoder (direct loops, named methods) ---
def imp_dec_qual(q)
  mn = q["moduleName"]
  { "mod" => mn.nil? ? nil : mn.join("."), "id" => q["identifier"] }
end

def imp_dec_lit(mod_name, tt, is_expr, lit)
  lt = lit["literalType"]
  return { "k" => "LitInt", "v" => decode_int(lit["value"]) } if lt == "IntLiteral"
  return { "k" => "LitNumber", "v" => lit["value"] } if lt == "NumberLiteral"
  return { "k" => "LitString", "v" => decode_str_lit(lit["value"]) } if lt == "StringLiteral"
  return { "k" => "LitChar", "v" => lit["value"] } if lt == "CharLiteral"
  return { "k" => "LitBoolean", "v" => lit["value"] } if lt == "BooleanLiteral"
  if lt == "ArrayLiteral"
    vals = lit["value"]
    out = Array.new(vals.length)
    i = 0
    while i < vals.length
      out[i] = is_expr ? imp_dec_expr(mod_name, tt, vals[i]) : imp_dec_binder(mod_name, tt, vals[i])
      i += 1
    end
    return { "k" => "LitArray", "v" => out }
  end
  if lt == "ObjectLiteral"
    vals = lit["value"]
    out = Array.new(vals.length)
    i = 0
    while i < vals.length
      kv = vals[i]
      out[i] = [decode_str_lit(kv[0]), is_expr ? imp_dec_expr(mod_name, tt, kv[1]) : imp_dec_binder(mod_name, tt, kv[1])]
      i += 1
    end
    return { "k" => "LitRecord", "v" => out }
  end
  raise "Bad literal"
end

def imp_dec_binder(mod_name, tt, b)
  ann = decode_ann(mod_name, tt, b["annotation"], true)
  bt = b["binderType"]
  return { "k" => "BinderNull", "ann" => ann } if bt == "NullBinder"
  return { "k" => "BinderVar", "ann" => ann, "id" => b["identifier"] } if bt == "VarBinder"
  return { "k" => "BinderLit", "ann" => ann, "lit" => imp_dec_lit(mod_name, tt, false, b["literal"]) } if bt == "LiteralBinder"
  if bt == "ConstructorBinder"
    raw_bs = b["binders"]
    bs = Array.new(raw_bs.length)
    i = 0
    while i < raw_bs.length
      bs[i] = imp_dec_binder(mod_name, tt, raw_bs[i])
      i += 1
    end
    ct = b["name"].nil? ? b["constructorName"] : b["name"]
    return { "k" => "BinderConstructor", "ann" => ann, "ty" => imp_dec_qual(b["typeName"]), "ct" => imp_dec_qual(ct), "bs" => bs }
  end
  return { "k" => "BinderNamed", "ann" => ann, "id" => b["identifier"], "b" => imp_dec_binder(mod_name, tt, b["binder"]) } if bt == "NamedBinder"
  raise "Bad binder"
end

def imp_dec_expr(mod_name, tt, e)
  ann = decode_ann(mod_name, tt, e["annotation"], true)
  et = e["type"]
  return { "k" => "ExprVar", "ann" => ann, "v" => imp_dec_qual(e["value"]) } if et == "Var"
  return { "k" => "ExprLit", "ann" => ann, "lit" => imp_dec_lit(mod_name, tt, true, e["value"]) } if et == "Literal"
  if et == "Constructor"
    raw_fs = e["fields"].nil? ? e["fieldNames"] : e["fields"]
    ct = e["name"].nil? ? e["constructorName"] : e["name"]
    fs = Array.new(raw_fs.length)
    i = 0
    while i < raw_fs.length
      fs[i] = decode_str_lit(raw_fs[i])
      i += 1
    end
    return { "k" => "ExprConstructor", "ann" => ann, "ty" => e["typeName"], "ct" => ct, "fs" => fs }
  end
  return { "k" => "ExprAccessor", "ann" => ann, "e" => imp_dec_expr(mod_name, tt, e["expression"]), "f" => decode_str_lit(e["fieldName"]) } if et == "Accessor"
  if et == "ObjectUpdate"
    raw_us = e["updates"]
    us = Array.new(raw_us.length)
    i = 0
    while i < raw_us.length
      kv = raw_us[i]
      us[i] = [decode_str_lit(kv[0]), imp_dec_expr(mod_name, tt, kv[1])]
      i += 1
    end
    return { "k" => "ExprUpdate", "ann" => ann, "e" => imp_dec_expr(mod_name, tt, e["expression"]), "us" => us }
  end
  return { "k" => "ExprAbs", "ann" => ann, "arg" => e["argument"], "body" => imp_dec_expr(mod_name, tt, e["body"]) } if et == "Abs"
  return { "k" => "ExprApp", "ann" => ann, "fn" => imp_dec_expr(mod_name, tt, e["abstraction"]), "arg" => imp_dec_expr(mod_name, tt, e["argument"]) } if et == "App"
  return { "k" => "ExprTypeApp", "ann" => ann, "e" => imp_dec_expr(mod_name, tt, e["expression"]), "t" => tt[e["typeArgument"]] } if et == "TypeApp"
  if et == "Case"
    raw_es = e["caseExpressions"]
    es = Array.new(raw_es.length)
    i = 0
    while i < raw_es.length
      es[i] = imp_dec_expr(mod_name, tt, raw_es[i])
      i += 1
    end
    raw_alts = e["caseAlternatives"]
    alts = Array.new(raw_alts.length)
    i = 0
    while i < raw_alts.length
      a = raw_alts[i]
      raw_bs = a["binders"]
      bs = Array.new(raw_bs.length)
      j = 0
      while j < raw_bs.length
        bs[j] = imp_dec_binder(mod_name, tt, raw_bs[j])
        j += 1
      end
      g = if a["isGuarded"]
            raw_gs = a["expressions"]
            gs = Array.new(raw_gs.length)
            k = 0
            while k < raw_gs.length
              ge = raw_gs[k]
              gs[k] = { "c" => imp_dec_expr(mod_name, tt, ge["guard"]), "e" => imp_dec_expr(mod_name, tt, ge["expression"]) }
              k += 1
            end
            { "k" => "Guarded", "gs" => gs }
          else
            { "k" => "Unconditional", "e" => imp_dec_expr(mod_name, tt, a["expression"]) }
          end
      alts[i] = { "bs" => bs, "g" => g }
      i += 1
    end
    return { "k" => "ExprCase", "ann" => ann, "es" => es, "alts" => alts }
  end
  if et == "Let"
    raw_bs = e["binds"]
    bs = Array.new(raw_bs.length)
    i = 0
    while i < raw_bs.length
      bs[i] = imp_dec_bind(mod_name, tt, raw_bs[i])
      i += 1
    end
    return { "k" => "ExprLet", "ann" => ann, "bs" => bs, "e" => imp_dec_expr(mod_name, tt, e["expression"]) }
  end
  raise "Bad expr"
end

def imp_dec_bind(mod_name, tt, b)
  if b["bindType"] == "NonRec"
    return {
      "k" => "NonRec",
      "b" => {
        "ann" => decode_ann(mod_name, tt, b["annotation"], true),
        "id" => b["identifier"],
        "e" => imp_dec_expr(mod_name, tt, b["expression"])
      }
    }
  end
  raw = b["binds"]
  bs = Array.new(raw.length)
  i = 0
  while i < raw.length
    item = raw[i]
    bs[i] = {
      "ann" => decode_ann(mod_name, tt, item["annotation"], true),
      "id" => item["identifier"],
      "e" => imp_dec_expr(mod_name, tt, item["expression"])
    }
    i += 1
  end
  { "k" => "Rec", "bs" => bs }
end

def decode_module_imp(obj)
  tt = obj["typeTable"].nil? ? [] : resolve_type_table(obj["typeTable"])
  name = obj["moduleName"].join(".")
  path = obj["modulePath"]
  sp = obj["sourceSpan"]
  span = {
    "path" => path,
    "start" => { "line" => sp["start"][0], "column" => sp["start"][1] },
    "end" => { "line" => sp["end"][0], "column" => sp["end"][1] }
  }
  raw_imports = obj["imports"]
  imports = Array.new(raw_imports.length)
  i = 0
  while i < raw_imports.length
    im = raw_imports[i]
    imports[i] = { "ann" => decode_ann(name, tt, im["annotation"], true), "mod" => im["moduleName"].join(".") }
    i += 1
  end
  re_exports = []
  obj["reExports"].each do |mn, arr|
    arr.each { |ident| re_exports << { "mod" => mn.to_s, "id" => ident } }
  end
  data_decls = []
  (obj["dataDecls"] || []).each do |d|
    cs = []
    d["constructors"].each do |c|
      raw_fs = c["fields"].nil? ? c["fieldTypes"] : c["fields"]
      cs << { "name" => c["name"].nil? ? c["constructorName"] : c["name"], "fields" => raw_fs.map { |fid| tt[fid] } }
    end
    data_decls << {
      "name" => d["name"].nil? ? d["typeName"] : d["name"],
      "vars" => d["vars"].nil? ? (d["typeVars"] || []) : d["vars"],
      "ctors" => cs
    }
  end
  class_decls = []
  (obj["classDecls"] || []).each do |c|
    scs = c["superclasses"].map { |s| [s["fqn"], s["args"].map { |aid| tt[aid] }] }
    ms = c["methods"].map { |m| [m["name"], tt[m["type"]]] }
    class_decls << { "name" => c["name"], "vars" => c["vars"] || [], "scs" => scs, "ms" => ms }
  end
  raw_decls = obj["decls"]
  decls = Array.new(raw_decls.length)
  i = 0
  while i < raw_decls.length
    decls[i] = imp_dec_bind(name, tt, raw_decls[i])
    i += 1
  end
  f_anns = obj["foreignAnnotations"] || {}
  foreign = obj["foreign"].map { |ident| [ident, f_anns.key?(ident) ? decode_ann(name, tt, f_anns[ident], false)["type"] : nil] }
  foreign.sort_by! { |kv| kv[0] }
  comments = obj["comments"].map { |c| c.key?("LineComment") ? { "k" => "LineComment", "v" => c["LineComment"] } : { "k" => "BlockComment", "v" => c["BlockComment"] } }
  {
    "name" => name, "path" => path, "span" => span,
    "imports" => imports, "exports" => obj["exports"], "reExports" => re_exports,
    "dataDecls" => data_decls, "classDecls" => class_decls, "decls" => decls,
    "foreign" => foreign, "comments" => comments
  }
end

# Canonical fingerprinter matching Test.JsonTypedAst.purs 1-to-1
def f_opt(v)
  v.nil? ? ["Nothing"] : ["Just", yield(v)]
end

def f_span(s)
  ["SourceSpan", s["path"], ["SourcePos", s["start"]["line"], s["start"]["column"]], ["SourcePos", s["end"]["line"], s["end"]["column"]]]
end

def f_type(t)
  k = t["k"]
  return [k] if STATIC_TYPES[k]
  return [k, t["v"]] if k == "TypeLevelString" || k == "TypeVar"
  return ["Array", f_type(t["el"])] if k == "Array"
  return ["ADT", t["name"], t["fqn"], t["args"].map { |x| f_type(x) }] if k == "ADT"
  return ["TypeApp", f_type(t["base"]), t["args"].map { |x| f_type(x) }] if k == "TypeApp"
  return ["Func", t["args"].map { |x| f_type(x) }, f_type(t["ret"])] if k == "Func"
  return ["Row", t["fields"].map { |kv| [kv[0], f_type(kv[1])] }, f_opt(t["tail"]) { |x| f_type(x) }] if k == "Row"
  return ["Record", f_type(t["row"])] if k == "Record"
  return ["ForAll", t["vars"], f_type(t["body"])] if k == "ForAll"
  return ["ConstrainedType", t["cs"].map { |ca| [ca[0], ca[1].map { |x| f_type(x) }] }, f_type(t["body"])] if k == "ConstrainedType"
  raise "Bad type #{k}"
end

def f_meta(m)
  m["k"] == "IsConstructor" ? ["IsConstructor", [m["ct"]], m["ids"]] : [m["k"]]
end

def f_bid(b)
  ["SourceBindingId", b["modName"], b["id"]]
end

def f_usage(u)
  [
    "SourceUsage",
    f_opt(u["bu"]) { |b| ["BindingUsage", f_bid(b["binding"]), f_opt(b["maxUses"]) { |x| x }, f_opt(b["esc"]) { |x| x }] },
    f_opt(u["vu"]) { |v| ["VariableUse", f_bid(v["binding"]), f_opt(v["lastLocalUse"]) { |x| x }] }
  ]
end

def f_ann(a)
  ["Ann", f_span(a["span"]), f_opt(a["meta"]) { |x| f_meta(x) }, f_opt(a["type"]) { |x| f_type(x) }, f_opt(a["usage"]) { |x| f_usage(x) }]
end

def f_qual(q)
  ["Qualified", f_opt(q["mod"]) { |x| x }, q["id"]]
end

def f_lit(lit, &blk)
  k = lit["k"]
  return [k, lit["v"]] if k == "LitInt" || k == "LitNumber" || k == "LitString" || k == "LitChar" || k == "LitBoolean"
  return ["LitArray", lit["v"].map(&blk)] if k == "LitArray"
  return ["LitRecord", lit["v"].map { |kv| ["Prop", kv[0], blk.call(kv[1])] }] if k == "LitRecord"
  raise "Bad lit #{k}"
end

def f_binder(b)
  k = b["k"]
  return ["BinderNull", f_ann(b["ann"])] if k == "BinderNull"
  return ["BinderVar", f_ann(b["ann"]), b["id"]] if k == "BinderVar"
  return ["BinderNamed", f_ann(b["ann"]), b["id"], f_binder(b["b"])] if k == "BinderNamed"
  return ["BinderLit", f_ann(b["ann"]), f_lit(b["lit"]) { |x| f_binder(x) }] if k == "BinderLit"
  return ["BinderConstructor", f_ann(b["ann"]), f_qual(b["ty"]), f_qual(b["ct"]), b["bs"].map { |x| f_binder(x) }] if k == "BinderConstructor"
  raise "Bad binder #{k}"
end

def f_expr(e)
  k = e["k"]
  return ["ExprVar", f_ann(e["ann"]), f_qual(e["v"])] if k == "ExprVar"
  return ["ExprLit", f_ann(e["ann"]), f_lit(e["lit"]) { |x| f_expr(x) }] if k == "ExprLit"
  return ["ExprConstructor", f_ann(e["ann"]), e["ty"], e["ct"], e["fs"]] if k == "ExprConstructor"
  return ["ExprAccessor", f_ann(e["ann"]), f_expr(e["e"]), e["f"]] if k == "ExprAccessor"
  return ["ExprUpdate", f_ann(e["ann"]), f_expr(e["e"]), e["us"].map { |kv| ["Prop", kv[0], f_expr(kv[1])] }] if k == "ExprUpdate"
  return ["ExprAbs", f_ann(e["ann"]), e["arg"], f_expr(e["body"])] if k == "ExprAbs"
  return ["ExprApp", f_ann(e["ann"]), f_expr(e["fn"]), f_expr(e["arg"])] if k == "ExprApp"
  if k == "ExprCase"
    return [
      "ExprCase",
      f_ann(e["ann"]),
      e["es"].map { |x| f_expr(x) },
      e["alts"].map do |a|
        [
          "CaseAlternative",
          a["bs"].map { |bd| f_binder(bd) },
          a["g"]["k"] == "Unconditional" ?
            ["Unconditional", f_expr(a["g"]["e"])] :
            ["Guarded", a["g"]["gs"].map { |g| ["Guard", f_expr(g["c"]), f_expr(g["e"])] }]
        ]
      end
    ]
  end
  return ["ExprLet", f_ann(e["ann"]), e["bs"].map { |b| f_bind(b) }, f_expr(e["e"])] if k == "ExprLet"
  return ["ExprTypeApp", f_ann(e["ann"]), f_expr(e["e"]), f_type(e["t"])] if k == "ExprTypeApp"
  raise "Bad expr #{k}"
end

def f_binding(b)
  ["Binding", f_ann(b["ann"]), b["id"], f_expr(b["e"])]
end

def f_bind(b)
  b["k"] == "NonRec" ? ["NonRec", f_binding(b["b"])] : ["Rec", b["bs"].map { |x| f_binding(x) }]
end

def f_module(m)
  [
    "Module",
    m["name"],
    m["path"],
    f_span(m["span"]),
    m["imports"].map { |i| ["Import", f_ann(i["ann"]), i["mod"]] },
    m["exports"],
    m["reExports"].map { |r| ["ReExport", r["mod"], r["id"]] },
    m["dataDecls"].map { |d| ["DataDecl", d["name"], d["vars"], d["ctors"].map { |c| ["DataConstructor", c["name"], c["fields"].map { |x| f_type(x) }] }] },
    m["classDecls"].map { |c| ["ClassDecl", c["name"], c["vars"], c["scs"].map { |s| [s[0], s[1].map { |x| f_type(x) }] }, c["ms"].map { |ms| [ms[0], f_type(ms[1])] }] },
    m["decls"].map { |b| f_bind(b) },
    m["foreign"].map { |f| [f[0], f_opt(f[1]) { |x| f_type(x) }] },
    m["comments"].map { |c| [c["k"], c["v"]] }
  ]
end

def decode_for_mode(mode, j)
  mode == "ffi" ? decode_module_fp(j) : decode_module_imp(j)
end

corpus_path = ENV["DIAG_CORPUS"]
raise "DIAG_CORPUS is required" if corpus_path.nil? || corpus_path.empty?

files = JSON.parse(File.read(corpus_path, encoding: "UTF-8"), max_nesting: false)
texts = []
parsed = []
expected_json = []
expected_ast = []
files.each do |f|
  texts << f["contents"]
  p = JSON.parse(f["contents"], max_nesting: false)
  parsed << p
  expected_json << hash_val(p)
  expected_ast << hash_val(f_module(decode_for_mode(mode, p)))
end

n = texts.length
_sink = nil
phases = {}
%w[parse decode combined].each do |phase|
  samples = []
  7.times do |p_idx|
    results = Array.new(n)
    start = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    i = 0
    while i < n
      r = if phase == "parse"
            JSON.parse(texts[i], max_nesting: false)
          elsif phase == "decode"
            decode_for_mode(mode, parsed[i])
          else
            decode_for_mode(mode, JSON.parse(texts[i], max_nesting: false))
          end
      results[i] = r
      _sink = r
      i += 1
    end
    elapsed = (Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - start) / 1000.0
    fps = (0...n).map { |idx| hash_val(phase == "parse" ? results[idx] : f_module(results[idx])) }
    exp = phase == "parse" ? expected_json : expected_ast
    raise "Unstable #{phase}" unless fps == exp
    samples << { "time_us" => elapsed } if p_idx >= 2
  end
  phases[phase] = { "samples" => samples, "time_us" => samples.map { |s| s["time_us"] }.min }
end

puts JSON.generate({
  "backend" => "ruby-" + mode,
  "modules" => n,
  "fingerprints" => expected_ast,
  "json_fingerprints" => expected_json,
  "phases" => phases,
  "ruby" => RUBY_VERSION
})
