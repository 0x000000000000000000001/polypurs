#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.IO.Compression;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Text;
using System.Text.Encodings.Web;
using System.Text.Json;
using System.Threading;

namespace JsonDiagnosticTast;

public static class CsTast
{
    private static readonly double TicksToMicros = 1_000_000.0 / Stopwatch.Frequency;
    private static readonly JsonDocumentOptions DocOptions = new JsonDocumentOptions { MaxDepth = 4096 };
    private static object? _sink;

    // -------------------------------------------------------------------------
    // Canonical JSON writer + SHA-256 (matching JsonTypedAst.cs bit-for-bit)
    // -------------------------------------------------------------------------
    private static string Sha256Hex(string canonical)
    {
        byte[] bytes = Encoding.UTF8.GetBytes(canonical);
        byte[] hash = SHA256.HashData(bytes);
        return Convert.ToHexString(hash).ToLowerInvariant();
    }

    private static string CanonicalHashRawJson(string text)
    {
        using var doc = JsonDocument.Parse(text, DocOptions);
        var sb = new StringBuilder(text.Length + 64);
        WriteCanonicalElement(doc.RootElement, sb);
        return Sha256Hex(sb.ToString());
    }

    private static void WriteCanonicalElement(JsonElement el, StringBuilder sb)
    {
        switch (el.ValueKind)
        {
            case JsonValueKind.Object:
            {
                var props = new List<JsonProperty>();
                foreach (var p in el.EnumerateObject()) props.Add(p);
                props.Sort((a, b) => string.CompareOrdinal(a.Name, b.Name));
                sb.Append('{');
                for (int i = 0; i < props.Count; i++)
                {
                    if (i > 0) sb.Append(',');
                    WriteJsonString(props[i].Name, sb);
                    sb.Append(':');
                    WriteCanonicalElement(props[i].Value, sb);
                }
                sb.Append('}');
                break;
            }
            case JsonValueKind.Array:
            {
                sb.Append('[');
                int idx = 0;
                foreach (var item in el.EnumerateArray())
                {
                    if (idx++ > 0) sb.Append(',');
                    WriteCanonicalElement(item, sb);
                }
                sb.Append(']');
                break;
            }
            case JsonValueKind.String:
                WriteJsonString(el.GetString() ?? string.Empty, sb);
                break;
            case JsonValueKind.Number:
                WriteJsNumber(el.GetDouble(), sb);
                break;
            case JsonValueKind.True:
                sb.Append("true");
                break;
            case JsonValueKind.False:
                sb.Append("false");
                break;
            default:
                sb.Append("null");
                break;
        }
    }

    private static void WriteJsNumber(double d, StringBuilder sb)
    {
        if (d == 0.0)
        {
            sb.Append('0');
            return;
        }
        double abs = Math.Abs(d);
        if (abs < 1e-6 || abs >= 1e21)
        {
            string s = d.ToString("0.#################e+0", CultureInfo.InvariantCulture);
            int eIdx = s.IndexOf('e');
            if (eIdx >= 0)
            {
                string mant = s.Substring(0, eIdx);
                string exp = s.Substring(eIdx + 1);
                char sign = exp[0];
                string digits = exp.Substring(1);
                if (digits.Length == 1 && sign == '-') digits = "0" + digits;
                sb.Append(mant).Append('e').Append(sign).Append(digits);
                return;
            }
        }
        if (d == Math.Truncate(d) && abs < 9007199254740992.0)
        {
            sb.Append(((long)d).ToString(CultureInfo.InvariantCulture));
            return;
        }
        sb.Append(d.ToString("G17", CultureInfo.InvariantCulture).Replace("E", "e"));
    }

    private static void WriteJsonString(string s, StringBuilder sb)
    {
        sb.Append('"');
        for (int i = 0; i < s.Length; i++)
        {
            char c = s[i];
            switch (c)
            {
                case '"': sb.Append("\\\""); break;
                case '\\': sb.Append("\\\\"); break;
                case '\b': sb.Append("\\b"); break;
                case '\f': sb.Append("\\f"); break;
                case '\n': sb.Append("\\n"); break;
                case '\r': sb.Append("\\r"); break;
                case '\t': sb.Append("\\t"); break;
                case '<': sb.Append("\\u003c"); break;
                case '>': sb.Append("\\u003e"); break;
                case '&': sb.Append("\\u0026"); break;
                case '\u2028': sb.Append("\\u2028"); break;
                case '\u2029': sb.Append("\\u2029"); break;
                default:
                    if (c < 0x20)
                    {
                        sb.Append("\\u").Append(((int)c).ToString("x4", CultureInfo.InvariantCulture));
                    }
                    else
                    {
                        sb.Append(c);
                    }
                    break;
            }
        }
        sb.Append('"');
    }

    // -------------------------------------------------------------------------
    // Typed AST model
    // -------------------------------------------------------------------------
    private sealed record TastPos(int Line, int Column);
    private sealed record TastSpan(string Path, TastPos Start, TastPos End);

    private static readonly TastSpan EmptySpan = new("<internal>", new TastPos(0, 0), new TastPos(0, 0));

    private sealed record BindingId(string ModName, int Id);
    private sealed record BindingUsage(BindingId Binding, int? MaxUses, bool? HasEscapingUseContext);
    private sealed record VariableUse(BindingId Binding, bool? LastLocalUse);
    private sealed record SourceUsage(BindingUsage? BindingUsage, VariableUse? VariableUse);

    private abstract record TastMeta;
    private sealed record MetaIsConstructor(string ConstructorType, string[] Identifiers) : TastMeta;
    private sealed record MetaSimple(string Kind) : TastMeta;

    private abstract record TastType;
    private sealed record TPrim(string Kind) : TastType
    {
        public static readonly TPrim TInt = new("Int");
        public static readonly TPrim TNumber = new("Number");
        public static readonly TPrim TString = new("String");
        public static readonly TPrim TChar = new("Char");
        public static readonly TPrim TBoolean = new("Boolean");
        public static readonly TPrim TUnit = new("Unit");
        public static readonly TPrim TAny = new("Any");
    }
    private sealed record TTypeVar(string Value) : TastType;
    private sealed record TTypeLevelString(string Value) : TastType;
    private sealed record TArray(TastType Element) : TastType;
    private sealed record TAdt(string Name, string[] Fqn, TastType[] Args) : TastType;
    private sealed record TTypeApp(TastType Base, TastType[] Args) : TastType;
    private sealed record TFunc(TastType[] Args, TastType Ret) : TastType;
    private sealed record TRowField(string Label, TastType Type);
    private sealed record TRow(TRowField[] Fields, TastType? Tail) : TastType;
    private sealed record TRecord(TastType Row) : TastType;
    private sealed record TForAll(string[] Vars, TastType Body) : TastType;
    private sealed record TTypeLam(string[] Vars, TastType Body) : TastType;
    private sealed record TConstraint(string[] Fqn, TastType[] Args);
    private sealed record TConstrainedType(TConstraint[] Constraints, TastType Body) : TastType;

    private sealed record TastAnn(TastSpan Span, TastMeta? Meta, TastType? Type, SourceUsage? Usage);
    private sealed record TastQual(string? Mod, string Id);

    private abstract record TastLit<T>;
    private sealed record LitInt<T>(int Value) : TastLit<T>;
    private sealed record LitNumber<T>(double Value) : TastLit<T>;
    private sealed record LitString<T>(string Value) : TastLit<T>;
    private sealed record LitChar<T>(string Value) : TastLit<T>;
    private sealed record LitBoolean<T>(bool Value) : TastLit<T>;
    private sealed record LitArray<T>(T[] Items) : TastLit<T>;
    private sealed record LitProp<T>(string Key, T Value);
    private sealed record LitRecord<T>(LitProp<T>[] Props) : TastLit<T>;

    private abstract record TastBinder(TastAnn Ann);
    private sealed record BinderNull(TastAnn Ann) : TastBinder(Ann);
    private sealed record BinderVar(TastAnn Ann, string Id) : TastBinder(Ann);
    private sealed record BinderNamed(TastAnn Ann, string Id, TastBinder Inner) : TastBinder(Ann);
    private sealed record BinderLit(TastAnn Ann, TastLit<TastBinder> Lit) : TastBinder(Ann);
    private sealed record BinderConstructor(TastAnn Ann, TastQual TypeName, TastQual CtorName, TastBinder[] Binders) : TastBinder(Ann);

    private sealed record TastGuard(TastExpr Cond, TastExpr Expr);
    private abstract record TastCaseGuard;
    private sealed record GuardUnconditional(TastExpr Expr) : TastCaseGuard;
    private sealed record GuardGuarded(TastGuard[] Guards) : TastCaseGuard;
    private sealed record TastCaseAlt(TastBinder[] Binders, TastCaseGuard Guard);

    private sealed record TastBinding(TastAnn Ann, string Id, TastExpr Expr);
    private abstract record TastBind;
    private sealed record BindNonRec(TastBinding Binding) : TastBind;
    private sealed record BindRec(TastBinding[] Bindings) : TastBind;

    private abstract record TastExpr(TastAnn Ann);
    private sealed record ExprVar(TastAnn Ann, TastQual Value) : TastExpr(Ann);
    private sealed record ExprLit(TastAnn Ann, TastLit<TastExpr> Lit) : TastExpr(Ann);
    private sealed record ExprConstructor(TastAnn Ann, string TypeName, string CtorName, string[] Fields) : TastExpr(Ann);
    private sealed record ExprAccessor(TastAnn Ann, TastExpr Expr, string Field) : TastExpr(Ann);
    private sealed record ExprUpdate(TastAnn Ann, TastExpr Expr, LitProp<TastExpr>[] Updates) : TastExpr(Ann);
    private sealed record ExprAbs(TastAnn Ann, string Arg, TastExpr Body) : TastExpr(Ann);
    private sealed record ExprApp(TastAnn Ann, TastExpr Fn, TastExpr Arg) : TastExpr(Ann);
    private sealed record ExprTypeApp(TastAnn Ann, TastExpr Expr, TastType TypeArg) : TastExpr(Ann);
    private sealed record ExprCase(TastAnn Ann, TastExpr[] Exprs, TastCaseAlt[] Alts) : TastExpr(Ann);
    private sealed record ExprLet(TastAnn Ann, TastBind[] Binds, TastExpr Body) : TastExpr(Ann);

    private sealed record TastImport(TastAnn Ann, string Mod);
    private sealed record TastReExport(string Mod, string Id);
    private sealed record TastDataCtor(string Name, TastType[] Fields);
    private sealed record TastDataDecl(string Name, string[] Vars, TastDataCtor[] Ctors);
    private sealed record TastMethod(string Name, TastType Type);
    private sealed record TastClassDecl(string Name, string[] Vars, TConstraint[] Superclasses, TastMethod[] Methods);
    private sealed record TastForeign(string Id, TastType? Type);
    private sealed record TastComment(string Kind, string Value);

    private sealed record TastModule(
        string Name,
        string Path,
        TastSpan Span,
        TastImport[] Imports,
        string[] Exports,
        TastReExport[] ReExports,
        TastDataDecl[] DataDecls,
        TastClassDecl[] ClassDecls,
        TastBind[] Decls,
        TastForeign[] Foreign,
        TastComment[] Comments);

    private abstract record TypeRef;
    private sealed record RefStatic(TastType Type) : TypeRef;
    private sealed record RefAdt(string Name, string[] Fqn, int[] Args) : TypeRef;
    private sealed record RefTypeApp(int Ctor, int[] Args) : TypeRef;
    private sealed record RefFunc(int[] Args, int Ret) : TypeRef;
    private sealed record RefArray(int Element) : TypeRef;
    private sealed record RefRecord(int Row) : TypeRef;
    private sealed record RefRowField(string Label, int TypeId);
    private sealed record RefRow(RefRowField[] Fields, int? Tail) : TypeRef;
    private sealed record RefForAll(string[] Vars, int Body) : TypeRef;
    private sealed record RefTypeLam(string[] Vars, int Body) : TypeRef;
    private sealed record RefConstraint(string[] Fqn, int[] Args);
    private sealed record RefConstrained(RefConstraint[] Constraints, int Body) : TypeRef;

    private static TastType PrimByName(string name) => name switch
    {
        "Int" => TPrim.TInt,
        "Number" => TPrim.TNumber,
        "String" => TPrim.TString,
        "Char" => TPrim.TChar,
        "Boolean" => TPrim.TBoolean,
        "Unit" => TPrim.TUnit,
        "Any" => TPrim.TAny,
        _ => throw new InvalidOperationException("Unknown primitive type: " + name)
    };

    private static TastType[] ResolveTypeTable(TypeRef[] refs)
    {
        int n = refs.Length;
        var res = new TastType?[n];
        var pending = new List<int>(n);
        for (int i = 0; i < n; i++) pending.Add(i);

        TastType? GetId(bool force, int idx)
        {
            TastType? v = (idx >= 0 && idx < n) ? res[idx] : null;
            if (v is not null) return v;
            return force ? TPrim.TAny : null;
        }

        TastType[]? GetArgs(bool force, int[] ids)
        {
            var outArr = new TastType[ids.Length];
            for (int i = 0; i < ids.Length; i++)
            {
                var v = GetId(force, ids[i]);
                if (v is null) return null;
                outArr[i] = v;
            }
            return outArr;
        }

        TastType? ResolveOne(bool force, TypeRef r)
        {
            switch (r)
            {
                case RefStatic st: return st.Type;
                case RefAdt adt:
                {
                    var a = GetArgs(force, adt.Args);
                    return a is not null ? new TAdt(adt.Name, adt.Fqn, a) : null;
                }
                case RefTypeApp ta:
                {
                    var c = GetId(force, ta.Ctor);
                    if (c is null) return null;
                    var a = GetArgs(force, ta.Args);
                    return a is not null ? new TTypeApp(c, a) : null;
                }
                case RefFunc fn:
                {
                    var a = GetArgs(force, fn.Args);
                    if (a is null) return null;
                    var ret = GetId(force, fn.Ret);
                    return ret is not null ? new TFunc(a, ret) : null;
                }
                case RefArray arr:
                {
                    var el = GetId(force, arr.Element);
                    return el is not null ? new TArray(el) : null;
                }
                case RefRecord rec:
                {
                    var row = GetId(force, rec.Row);
                    return row is not null ? new TRecord(row) : null;
                }
                case RefRow row:
                {
                    var fs = new TRowField[row.Fields.Length];
                    for (int i = 0; i < row.Fields.Length; i++)
                    {
                        var t = GetId(force, row.Fields[i].TypeId);
                        if (t is null) return null;
                        fs[i] = new TRowField(row.Fields[i].Label, t);
                    }
                    if (!row.Tail.HasValue) return new TRow(fs, null);
                    var tl = GetId(force, row.Tail.Value);
                    return tl is not null ? new TRow(fs, tl) : null;
                }
                case RefForAll fa:
                {
                    var b = GetId(force, fa.Body);
                    return b is not null ? new TForAll(fa.Vars, b) : null;
                }
                case RefTypeLam tl:
                {
                    var b = GetId(force, tl.Body);
                    return b is not null ? new TTypeLam(tl.Vars, b) : null;
                }
                case RefConstrained ct:
                {
                    var cs = new TConstraint[ct.Constraints.Length];
                    for (int i = 0; i < ct.Constraints.Length; i++)
                    {
                        var a = GetArgs(force, ct.Constraints[i].Args);
                        if (a is null) return null;
                        cs[i] = new TConstraint(ct.Constraints[i].Fqn, a);
                    }
                    var b = GetId(force, ct.Body);
                    return b is not null ? new TConstrainedType(cs, b) : null;
                }
                default: return null;
            }
        }

        void Settle()
        {
            while (true)
            {
                var next = new List<int>(pending.Count);
                for (int i = 0; i < pending.Count; i++)
                {
                    int ix = pending[i];
                    var v = ResolveOne(false, refs[ix]);
                    if (v is not null) res[ix] = v;
                    else next.Add(ix);
                }
                if (next.Count == pending.Count) break;
                pending = next;
            }
        }

        Settle();
        while (pending.Count > 0)
        {
            int ix = pending[0];
            pending.RemoveAt(0);
            res[ix] = ResolveOne(true, refs[ix])!;
            Settle();
        }

        var final = new TastType[n];
        for (int i = 0; i < n; i++) final[i] = res[i]!;
        return final;
    }

    // -------------------------------------------------------------------------
    // Canonical AST fingerprinter (matching JsonTypedAst.purs / py_tast.py 1-to-1)
    // -------------------------------------------------------------------------
    private static string FingerprintModule(TastModule m)
    {
        var sb = new StringBuilder(4096);
        WriteModule(m, sb);
        return Sha256Hex(sb.ToString());
    }

    private static void WriteOpt<T>(T? val, Action<T, StringBuilder> write, StringBuilder sb) where T : class
    {
        if (val is null) sb.Append("[\"Nothing\"]");
        else { sb.Append("[\"Just\","); write(val, sb); sb.Append(']'); }
    }

    private static void WriteOptInt(int? val, StringBuilder sb)
    {
        if (!val.HasValue) sb.Append("[\"Nothing\"]");
        else { sb.Append("[\"Just\","); sb.Append(val.Value.ToString(CultureInfo.InvariantCulture)); sb.Append(']'); }
    }

    private static void WriteOptBool(bool? val, StringBuilder sb)
    {
        if (!val.HasValue) sb.Append("[\"Nothing\"]");
        else sb.Append(val.Value ? "[\"Just\",true]" : "[\"Just\",false]");
    }

    private static void WriteStrings(string[] xs, StringBuilder sb)
    {
        sb.Append('[');
        for (int i = 0; i < xs.Length; i++)
        {
            if (i > 0) sb.Append(',');
            WriteJsonString(xs[i], sb);
        }
        sb.Append(']');
    }

    private static void WriteSpan(TastSpan s, StringBuilder sb)
    {
        sb.Append("[\"SourceSpan\",");
        WriteJsonString(s.Path, sb);
        sb.Append(",[\"SourcePos\",");
        sb.Append(s.Start.Line.ToString(CultureInfo.InvariantCulture));
        sb.Append(',');
        sb.Append(s.Start.Column.ToString(CultureInfo.InvariantCulture));
        sb.Append("],[\"SourcePos\",");
        sb.Append(s.End.Line.ToString(CultureInfo.InvariantCulture));
        sb.Append(',');
        sb.Append(s.End.Column.ToString(CultureInfo.InvariantCulture));
        sb.Append("]]");
    }

    private static void WriteType(TastType t, StringBuilder sb)
    {
        switch (t)
        {
            case TPrim p: sb.Append("[\"").Append(p.Kind).Append("\"]"); break;
            case TTypeVar tv: sb.Append("[\"TypeVar\","); WriteJsonString(tv.Value, sb); sb.Append(']'); break;
            case TTypeLevelString tls: sb.Append("[\"TypeLevelString\","); WriteJsonString(tls.Value, sb); sb.Append(']'); break;
            case TArray arr: sb.Append("[\"Array\","); WriteType(arr.Element, sb); sb.Append(']'); break;
            case TAdt adt:
                sb.Append("[\"ADT\","); WriteJsonString(adt.Name, sb); sb.Append(','); WriteStrings(adt.Fqn, sb); sb.Append(",[");
                for (int i = 0; i < adt.Args.Length; i++) { if (i > 0) sb.Append(','); WriteType(adt.Args[i], sb); }
                sb.Append("]]");
                break;
            case TTypeApp ta:
                sb.Append("[\"TypeApp\","); WriteType(ta.Base, sb); sb.Append(",[");
                for (int i = 0; i < ta.Args.Length; i++) { if (i > 0) sb.Append(','); WriteType(ta.Args[i], sb); }
                sb.Append("]]");
                break;
            case TFunc fn:
                sb.Append("[\"Func\",[");
                for (int i = 0; i < fn.Args.Length; i++) { if (i > 0) sb.Append(','); WriteType(fn.Args[i], sb); }
                sb.Append("],"); WriteType(fn.Ret, sb); sb.Append(']');
                break;
            case TRow row:
                sb.Append("[\"Row\",[");
                for (int i = 0; i < row.Fields.Length; i++)
                {
                    if (i > 0) sb.Append(',');
                    sb.Append('['); WriteJsonString(row.Fields[i].Label, sb); sb.Append(','); WriteType(row.Fields[i].Type, sb); sb.Append(']');
                }
                sb.Append("],"); WriteOpt(row.Tail, WriteType, sb); sb.Append(']');
                break;
            case TRecord rec: sb.Append("[\"Record\","); WriteType(rec.Row, sb); sb.Append(']'); break;
            case TForAll fa: sb.Append("[\"ForAll\","); WriteStrings(fa.Vars, sb); sb.Append(','); WriteType(fa.Body, sb); sb.Append(']'); break;
            case TTypeLam tl: sb.Append("[\"TypeLam\","); WriteStrings(tl.Vars, sb); sb.Append(','); WriteType(tl.Body, sb); sb.Append(']'); break;
            case TConstrainedType ct:
                sb.Append("[\"ConstrainedType\",[");
                for (int i = 0; i < ct.Constraints.Length; i++) { if (i > 0) sb.Append(','); WriteConstraint(ct.Constraints[i], sb); }
                sb.Append("],"); WriteType(ct.Body, sb); sb.Append(']');
                break;
        }
    }

    private static void WriteConstraint(TConstraint c, StringBuilder sb)
    {
        sb.Append('['); WriteStrings(c.Fqn, sb); sb.Append(",[");
        for (int i = 0; i < c.Args.Length; i++) { if (i > 0) sb.Append(','); WriteType(c.Args[i], sb); }
        sb.Append("]]");
    }

    private static void WriteMeta(TastMeta m, StringBuilder sb)
    {
        switch (m)
        {
            case MetaIsConstructor ic:
                sb.Append("[\"IsConstructor\",["); WriteJsonString(ic.ConstructorType, sb); sb.Append("],"); WriteStrings(ic.Identifiers, sb); sb.Append(']');
                break;
            case MetaSimple ms:
                sb.Append('['); WriteJsonString(ms.Kind, sb); sb.Append(']');
                break;
        }
    }

    private static void WriteBindingId(BindingId b, StringBuilder sb)
    {
        sb.Append("[\"SourceBindingId\","); WriteJsonString(b.ModName, sb); sb.Append(','); sb.Append(b.Id.ToString(CultureInfo.InvariantCulture)); sb.Append(']');
    }

    private static void WriteUsage(SourceUsage u, StringBuilder sb)
    {
        sb.Append("[\"SourceUsage\",");
        WriteOpt(u.BindingUsage, static (bu, s) =>
        {
            s.Append("[\"BindingUsage\","); WriteBindingId(bu.Binding, s); s.Append(','); WriteOptInt(bu.MaxUses, s); s.Append(','); WriteOptBool(bu.HasEscapingUseContext, s); s.Append(']');
        }, sb);
        sb.Append(',');
        WriteOpt(u.VariableUse, static (vu, s) =>
        {
            s.Append("[\"VariableUse\","); WriteBindingId(vu.Binding, s); s.Append(','); WriteOptBool(vu.LastLocalUse, s); s.Append(']');
        }, sb);
        sb.Append(']');
    }

    private static void WriteAnn(TastAnn a, StringBuilder sb)
    {
        sb.Append("[\"Ann\","); WriteSpan(a.Span, sb); sb.Append(',');
        WriteOpt(a.Meta, WriteMeta, sb); sb.Append(',');
        WriteOpt(a.Type, WriteType, sb); sb.Append(',');
        WriteOpt(a.Usage, WriteUsage, sb); sb.Append(']');
    }

    private static void WriteQual(TastQual q, StringBuilder sb)
    {
        sb.Append("[\"Qualified\","); WriteOpt(q.Mod, WriteJsonString, sb); sb.Append(','); WriteJsonString(q.Id, sb); sb.Append(']');
    }

    private static void WriteLit<T>(TastLit<T> lit, Action<T, StringBuilder> writeItem, StringBuilder sb)
    {
        switch (lit)
        {
            case LitInt<T> li: sb.Append("[\"LitInt\","); sb.Append(li.Value.ToString(CultureInfo.InvariantCulture)); sb.Append(']'); break;
            case LitNumber<T> ln: sb.Append("[\"LitNumber\","); WriteJsNumber(ln.Value, sb); sb.Append(']'); break;
            case LitString<T> ls: sb.Append("[\"LitString\","); WriteJsonString(ls.Value, sb); sb.Append(']'); break;
            case LitChar<T> lc: sb.Append("[\"LitChar\","); WriteJsonString(lc.Value, sb); sb.Append(']'); break;
            case LitBoolean<T> lb: sb.Append(lb.Value ? "[\"LitBoolean\",true]" : "[\"LitBoolean\",false]"); break;
            case LitArray<T> la:
                sb.Append("[\"LitArray\",[");
                for (int i = 0; i < la.Items.Length; i++) { if (i > 0) sb.Append(','); writeItem(la.Items[i], sb); }
                sb.Append("]]");
                break;
            case LitRecord<T> lr:
                sb.Append("[\"LitRecord\",[");
                for (int i = 0; i < lr.Props.Length; i++)
                {
                    if (i > 0) sb.Append(',');
                    sb.Append("[\"Prop\","); WriteJsonString(lr.Props[i].Key, sb); sb.Append(','); writeItem(lr.Props[i].Value, sb); sb.Append(']');
                }
                sb.Append("]]");
                break;
        }
    }

    private static void WriteBinder(TastBinder b, StringBuilder sb)
    {
        switch (b)
        {
            case BinderNull bn: sb.Append("[\"BinderNull\","); WriteAnn(bn.Ann, sb); sb.Append(']'); break;
            case BinderVar bv: sb.Append("[\"BinderVar\","); WriteAnn(bv.Ann, sb); sb.Append(','); WriteJsonString(bv.Id, sb); sb.Append(']'); break;
            case BinderNamed bnm: sb.Append("[\"BinderNamed\","); WriteAnn(bnm.Ann, sb); sb.Append(','); WriteJsonString(bnm.Id, sb); sb.Append(','); WriteBinder(bnm.Inner, sb); sb.Append(']'); break;
            case BinderLit bl: sb.Append("[\"BinderLit\","); WriteAnn(bl.Ann, sb); sb.Append(','); WriteLit(bl.Lit, WriteBinder, sb); sb.Append(']'); break;
            case BinderConstructor bc:
                sb.Append("[\"BinderConstructor\","); WriteAnn(bc.Ann, sb); sb.Append(','); WriteQual(bc.TypeName, sb); sb.Append(','); WriteQual(bc.CtorName, sb); sb.Append(",[");
                for (int i = 0; i < bc.Binders.Length; i++) { if (i > 0) sb.Append(','); WriteBinder(bc.Binders[i], sb); }
                sb.Append("]]");
                break;
        }
    }

    private static void WriteExpr(TastExpr e, StringBuilder sb)
    {
        switch (e)
        {
            case ExprVar ev: sb.Append("[\"ExprVar\","); WriteAnn(ev.Ann, sb); sb.Append(','); WriteQual(ev.Value, sb); sb.Append(']'); break;
            case ExprLit el: sb.Append("[\"ExprLit\","); WriteAnn(el.Ann, sb); sb.Append(','); WriteLit(el.Lit, WriteExpr, sb); sb.Append(']'); break;
            case ExprConstructor ec:
                sb.Append("[\"ExprConstructor\","); WriteAnn(ec.Ann, sb); sb.Append(','); WriteJsonString(ec.TypeName, sb); sb.Append(','); WriteJsonString(ec.CtorName, sb); sb.Append(','); WriteStrings(ec.Fields, sb); sb.Append(']');
                break;
            case ExprAccessor ea:
                sb.Append("[\"ExprAccessor\","); WriteAnn(ea.Ann, sb); sb.Append(','); WriteExpr(ea.Expr, sb); sb.Append(','); WriteJsonString(ea.Field, sb); sb.Append(']');
                break;
            case ExprUpdate eu:
                sb.Append("[\"ExprUpdate\","); WriteAnn(eu.Ann, sb); sb.Append(','); WriteExpr(eu.Expr, sb); sb.Append(",[");
                for (int i = 0; i < eu.Updates.Length; i++)
                {
                    if (i > 0) sb.Append(',');
                    sb.Append("[\"Prop\","); WriteJsonString(eu.Updates[i].Key, sb); sb.Append(','); WriteExpr(eu.Updates[i].Value, sb); sb.Append(']');
                }
                sb.Append("]]");
                break;
            case ExprAbs ab: sb.Append("[\"ExprAbs\","); WriteAnn(ab.Ann, sb); sb.Append(','); WriteJsonString(ab.Arg, sb); sb.Append(','); WriteExpr(ab.Body, sb); sb.Append(']'); break;
            case ExprApp ap: sb.Append("[\"ExprApp\","); WriteAnn(ap.Ann, sb); sb.Append(','); WriteExpr(ap.Fn, sb); sb.Append(','); WriteExpr(ap.Arg, sb); sb.Append(']'); break;
            case ExprCase cs:
                sb.Append("[\"ExprCase\","); WriteAnn(cs.Ann, sb); sb.Append(",[");
                for (int i = 0; i < cs.Exprs.Length; i++) { if (i > 0) sb.Append(','); WriteExpr(cs.Exprs[i], sb); }
                sb.Append("],[");
                for (int i = 0; i < cs.Alts.Length; i++)
                {
                    if (i > 0) sb.Append(',');
                    var alt = cs.Alts[i];
                    sb.Append("[\"CaseAlternative\",[");
                    for (int j = 0; j < alt.Binders.Length; j++) { if (j > 0) sb.Append(','); WriteBinder(alt.Binders[j], sb); }
                    sb.Append("],");
                    if (alt.Guard is GuardUnconditional u) { sb.Append("[\"Unconditional\","); WriteExpr(u.Expr, sb); sb.Append(']'); }
                    else if (alt.Guard is GuardGuarded gd)
                    {
                        sb.Append("[\"Guarded\",[");
                        for (int j = 0; j < gd.Guards.Length; j++)
                        {
                            if (j > 0) sb.Append(',');
                            sb.Append("[\"Guard\","); WriteExpr(gd.Guards[j].Cond, sb); sb.Append(','); WriteExpr(gd.Guards[j].Expr, sb); sb.Append(']');
                        }
                        sb.Append("]]");
                    }
                    sb.Append(']');
                }
                sb.Append("]]");
                break;
            case ExprLet lt:
                sb.Append("[\"ExprLet\","); WriteAnn(lt.Ann, sb); sb.Append(",[");
                for (int i = 0; i < lt.Binds.Length; i++) { if (i > 0) sb.Append(','); WriteBind(lt.Binds[i], sb); }
                sb.Append("],"); WriteExpr(lt.Body, sb); sb.Append(']');
                break;
            case ExprTypeApp ta: sb.Append("[\"ExprTypeApp\","); WriteAnn(ta.Ann, sb); sb.Append(','); WriteExpr(ta.Expr, sb); sb.Append(','); WriteType(ta.TypeArg, sb); sb.Append(']'); break;
        }
    }

    private static void WriteBinding(TastBinding b, StringBuilder sb)
    {
        sb.Append("[\"Binding\","); WriteAnn(b.Ann, sb); sb.Append(','); WriteJsonString(b.Id, sb); sb.Append(','); WriteExpr(b.Expr, sb); sb.Append(']');
    }

    private static void WriteBind(TastBind b, StringBuilder sb)
    {
        switch (b)
        {
            case BindNonRec nr: sb.Append("[\"NonRec\","); WriteBinding(nr.Binding, sb); sb.Append(']'); break;
            case BindRec rec:
                sb.Append("[\"Rec\",[");
                for (int i = 0; i < rec.Bindings.Length; i++) { if (i > 0) sb.Append(','); WriteBinding(rec.Bindings[i], sb); }
                sb.Append("]]");
                break;
        }
    }

    private static void WriteModule(TastModule m, StringBuilder sb)
    {
        sb.Append("[\"Module\","); WriteJsonString(m.Name, sb); sb.Append(','); WriteJsonString(m.Path, sb); sb.Append(','); WriteSpan(m.Span, sb); sb.Append(",[");
        for (int i = 0; i < m.Imports.Length; i++) { if (i > 0) sb.Append(','); sb.Append("[\"Import\","); WriteAnn(m.Imports[i].Ann, sb); sb.Append(','); WriteJsonString(m.Imports[i].Mod, sb); sb.Append(']'); }
        sb.Append("],"); WriteStrings(m.Exports, sb); sb.Append(",[");
        for (int i = 0; i < m.ReExports.Length; i++) { if (i > 0) sb.Append(','); sb.Append("[\"ReExport\","); WriteJsonString(m.ReExports[i].Mod, sb); sb.Append(','); WriteJsonString(m.ReExports[i].Id, sb); sb.Append(']'); }
        sb.Append("],[");
        for (int i = 0; i < m.DataDecls.Length; i++)
        {
            if (i > 0) sb.Append(',');
            var d = m.DataDecls[i];
            sb.Append("[\"DataDecl\","); WriteJsonString(d.Name, sb); sb.Append(','); WriteStrings(d.Vars, sb); sb.Append(",[");
            for (int j = 0; j < d.Ctors.Length; j++)
            {
                if (j > 0) sb.Append(',');
                var c = d.Ctors[j];
                sb.Append("[\"DataConstructor\","); WriteJsonString(c.Name, sb); sb.Append(",[");
                for (int k = 0; k < c.Fields.Length; k++) { if (k > 0) sb.Append(','); WriteType(c.Fields[k], sb); }
                sb.Append("]]");
            }
            sb.Append("]]");
        }
        sb.Append("],[");
        for (int i = 0; i < m.ClassDecls.Length; i++)
        {
            if (i > 0) sb.Append(',');
            var cl = m.ClassDecls[i];
            sb.Append("[\"ClassDecl\","); WriteJsonString(cl.Name, sb); sb.Append(','); WriteStrings(cl.Vars, sb); sb.Append(",[");
            for (int j = 0; j < cl.Superclasses.Length; j++) { if (j > 0) sb.Append(','); WriteConstraint(cl.Superclasses[j], sb); }
            sb.Append("],[");
            for (int j = 0; j < cl.Methods.Length; j++) { if (j > 0) sb.Append(','); sb.Append('['); WriteJsonString(cl.Methods[j].Name, sb); sb.Append(','); WriteType(cl.Methods[j].Type, sb); sb.Append(']'); }
            sb.Append("]]");
        }
        sb.Append("],[");
        for (int i = 0; i < m.Decls.Length; i++) { if (i > 0) sb.Append(','); WriteBind(m.Decls[i], sb); }
        sb.Append("],[");
        for (int i = 0; i < m.Foreign.Length; i++) { if (i > 0) sb.Append(','); sb.Append('['); WriteJsonString(m.Foreign[i].Id, sb); sb.Append(','); WriteOpt(m.Foreign[i].Type, WriteType, sb); sb.Append(']'); }
        sb.Append("],[");
        for (int i = 0; i < m.Comments.Length; i++) { if (i > 0) sb.Append(','); sb.Append('['); WriteJsonString(m.Comments[i].Kind, sb); sb.Append(','); WriteJsonString(m.Comments[i].Value, sb); sb.Append(']'); }
        sb.Append("]]");
    }

    // -------------------------------------------------------------------------
    // FP-style C# FFI: owned immutable JSON DOM + functional combinator decoder
    // -------------------------------------------------------------------------
    private abstract record JsonVal;
    private sealed record JNull : JsonVal { public static readonly JNull Instance = new(); }
    private sealed record JBool(bool Value) : JsonVal
    {
        public static readonly JBool True = new(true);
        public static readonly JBool False = new(false);
    }
    private sealed record JNum(double Value) : JsonVal;
    private sealed record JStr(string Value) : JsonVal;
    private sealed record JArr(ImmutableArray<JsonVal> Items) : JsonVal;
    private sealed record JObj(IReadOnlyDictionary<string, JsonVal> Fields) : JsonVal;

    private struct FpParser
    {
        private readonly string _src;
        private int _pos;

        public FpParser(string src) { _src = src; _pos = 0; }

        public JsonVal ParseDocument()
        {
            SkipWs();
            JsonVal val = ParseValue();
            SkipWs();
            if (_pos != _src.Length) throw new FormatException("Trailing JSON characters");
            return val;
        }

        private void SkipWs()
        {
            while (_pos < _src.Length)
            {
                char c = _src[_pos];
                if (c == ' ' || c == '\t' || c == '\n' || c == '\r') _pos++;
                else break;
            }
        }

        private JsonVal ParseValue()
        {
            SkipWs();
            if (_pos >= _src.Length) throw new FormatException("Unexpected end of JSON");
            char c = _src[_pos];
            return c switch
            {
                'n' => ParseLit("null", JNull.Instance),
                't' => ParseLit("true", JBool.True),
                'f' => ParseLit("false", JBool.False),
                '"' => new JStr(ParseString()),
                '[' => ParseArray(),
                '{' => ParseObject(),
                '-' or (>= '0' and <= '9') => new JNum(ParseNumber()),
                _ => throw new FormatException($"Unexpected char '{c}'")
            };
        }

        private JsonVal ParseLit(string lit, JsonVal res)
        {
            if (_pos + lit.Length > _src.Length || !_src.AsSpan(_pos, lit.Length).SequenceEqual(lit.AsSpan()))
                throw new FormatException($"Expected {lit}");
            _pos += lit.Length;
            return res;
        }

        private int ParseHex4()
        {
            if (_pos + 4 > _src.Length) throw new FormatException("Truncated unicode escape");
            int val = 0;
            for (int i = 0; i < 4; i++)
            {
                char c = _src[_pos + i];
                int d = c switch
                {
                    >= '0' and <= '9' => c - '0',
                    >= 'a' and <= 'f' => c - 'a' + 10,
                    >= 'A' and <= 'F' => c - 'A' + 10,
                    _ => throw new FormatException("Invalid hex digit")
                };
                val = (val << 4) | d;
            }
            _pos += 4;
            return val;
        }

        private string ParseString()
        {
            if (_pos >= _src.Length || _src[_pos] != '"') throw new FormatException("Expected string");
            _pos++;
            int start = _pos;
            while (_pos < _src.Length)
            {
                char c = _src[_pos];
                if (c == '"') { string plain = _src.Substring(start, _pos - start); _pos++; return plain; }
                if (c == '\\') break;
                if (c < 0x20) throw new FormatException("Unescaped control char");
                _pos++;
            }
            var sb = new StringBuilder(_pos - start + 16);
            sb.Append(_src, start, _pos - start);
            while (_pos < _src.Length)
            {
                char c = _src[_pos];
                if (c == '"') { _pos++; return sb.ToString(); }
                if (c == '\\')
                {
                    _pos++;
                    if (_pos >= _src.Length) throw new FormatException("Unterminated escape");
                    char esc = _src[_pos++];
                    switch (esc)
                    {
                        case '"': sb.Append('"'); break;
                        case '\\': sb.Append('\\'); break;
                        case '/': sb.Append('/'); break;
                        case 'b': sb.Append('\b'); break;
                        case 'f': sb.Append('\f'); break;
                        case 'n': sb.Append('\n'); break;
                        case 'r': sb.Append('\r'); break;
                        case 't': sb.Append('\t'); break;
                        case 'u': sb.Append((char)ParseHex4()); break;
                        default: throw new FormatException("Invalid escape");
                    }
                }
                else if (c < 0x20) throw new FormatException("Unescaped control char");
                else
                {
                    int segStart = _pos;
                    while (_pos < _src.Length) { char k = _src[_pos]; if (k == '"' || k == '\\' || k < 0x20) break; _pos++; }
                    sb.Append(_src, segStart, _pos - segStart);
                }
            }
            throw new FormatException("Unterminated string");
        }

        private double ParseNumber()
        {
            int start = _pos;
            if (_src[_pos] == '-') _pos++;
            if (_pos >= _src.Length) throw new FormatException("Invalid number");
            if (_src[_pos] == '0') _pos++;
            else if (_src[_pos] >= '1' && _src[_pos] <= '9') { _pos++; while (_pos < _src.Length && _src[_pos] >= '0' && _src[_pos] <= '9') _pos++; }
            else throw new FormatException("Invalid number");
            if (_pos < _src.Length && _src[_pos] == '.')
            {
                _pos++;
                if (_pos >= _src.Length || _src[_pos] < '0' || _src[_pos] > '9') throw new FormatException("Invalid fraction");
                while (_pos < _src.Length && _src[_pos] >= '0' && _src[_pos] <= '9') _pos++;
            }
            if (_pos < _src.Length && (_src[_pos] == 'e' || _src[_pos] == 'E'))
            {
                _pos++;
                if (_pos < _src.Length && (_src[_pos] == '+' || _src[_pos] == '-')) _pos++;
                if (_pos >= _src.Length || _src[_pos] < '0' || _src[_pos] > '9') throw new FormatException("Invalid exponent");
                while (_pos < _src.Length && _src[_pos] >= '0' && _src[_pos] <= '9') _pos++;
            }
            double val = double.Parse(_src.AsSpan(start, _pos - start), NumberStyles.Float, CultureInfo.InvariantCulture);
            if (!double.IsFinite(val)) throw new FormatException("Non-finite number");
            return val;
        }

        private JsonVal ParseArray()
        {
            _pos++; SkipWs();
            if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return new JArr(ImmutableArray<JsonVal>.Empty); }
            var builder = ImmutableArray.CreateBuilder<JsonVal>();
            while (true)
            {
                builder.Add(ParseValue());
                SkipWs();
                if (_pos >= _src.Length) throw new FormatException("Unterminated array");
                if (_src[_pos] == ',') _pos++;
                else if (_src[_pos] == ']') { _pos++; return new JArr(builder.ToImmutable()); }
                else throw new FormatException("Expected ',' or ']'");
            }
        }

        private JsonVal ParseObject()
        {
            _pos++; SkipWs();
            if (_pos < _src.Length && _src[_pos] == '}') { _pos++; return new JObj(ImmutableDictionary<string, JsonVal>.Empty); }
            var map = new Dictionary<string, JsonVal>(StringComparer.Ordinal);
            while (true)
            {
                SkipWs();
                string key = ParseString();
                SkipWs();
                if (_pos >= _src.Length || _src[_pos] != ':') throw new FormatException("Expected ':'");
                _pos++;
                map[key] = ParseValue();
                SkipWs();
                if (_pos >= _src.Length) throw new FormatException("Unterminated object");
                if (_src[_pos] == ',') _pos++;
                else if (_src[_pos] == '}') { _pos++; return new JObj(map); }
                else throw new FormatException("Expected ',' or '}'");
            }
        }
    }

    private static JsonVal ParseFp(string text) => new FpParser(text).ParseDocument();

    private static string CanonicalHashJsonVal(JsonVal val)
    {
        var sb = new StringBuilder(512);
        WriteCanonicalJsonVal(val, sb);
        return Sha256Hex(sb.ToString());
    }

    private static void WriteCanonicalJsonVal(JsonVal val, StringBuilder sb)
    {
        switch (val)
        {
            case JNull: sb.Append("null"); break;
            case JBool b: sb.Append(b.Value ? "true" : "false"); break;
            case JNum n: WriteJsNumber(n.Value, sb); break;
            case JStr s: WriteJsonString(s.Value, sb); break;
            case JArr a:
                sb.Append('[');
                for (int i = 0; i < a.Items.Length; i++) { if (i > 0) sb.Append(','); WriteCanonicalJsonVal(a.Items[i], sb); }
                sb.Append(']');
                break;
            case JObj o:
            {
                var keys = new List<string>(o.Fields.Keys);
                keys.Sort(StringComparer.Ordinal);
                sb.Append('{');
                for (int i = 0; i < keys.Count; i++) { if (i > 0) sb.Append(','); WriteJsonString(keys[i], sb); sb.Append(':'); WriteCanonicalJsonVal(o.Fields[keys[i]], sb); }
                sb.Append('}');
                break;
            }
        }
    }

    private static IReadOnlyDictionary<string, JsonVal> AsObjFp(JsonVal v) => v is JObj o ? o.Fields : throw new InvalidOperationException("Object");
    private static ImmutableArray<JsonVal> AsArrFp(JsonVal v) => v is JArr a ? a.Items : throw new InvalidOperationException("Array");
    private static string AsStrFp(JsonVal v) => v is JStr s ? s.Value : throw new InvalidOperationException("String");
    private static bool AsBoolFp(JsonVal v) => v is JBool b ? b.Value : throw new InvalidOperationException("Bool");
    private static double AsNumFp(JsonVal v) => v is JNum n && double.IsFinite(n.Value) ? n.Value : throw new InvalidOperationException("Number");

    private static int DecodeIntFp(JsonVal v)
    {
        double d = AsNumFp(v);
        if (Math.Floor(d) != d) throw new InvalidOperationException("Int");
        if (d == 2147483648.0) return int.MinValue;
        if (d < -2147483648.0 || d > 2147483647.0) throw new InvalidOperationException("Int range");
        return (int)d;
    }

    private static string DecodeStrLitFp(JsonVal v)
    {
        if (v is JStr s) return s.Value;
        if (v is JArr a)
        {
            var sb = new StringBuilder(a.Items.Length);
            for (int i = 0; i < a.Items.Length; i++)
            {
                int cp = (int)AsNumFp(a.Items[i]);
                if (cp > 0xFFFF) sb.Append(char.ConvertFromUtf32(cp));
                else sb.Append((char)cp);
            }
            return sb.ToString();
        }
        throw new InvalidOperationException("StringLiteral");
    }

    private static T[] MapArrFp<T>(ImmutableArray<JsonVal> items, Func<JsonVal, T> f)
    {
        var outArr = new T[items.Length];
        for (int i = 0; i < items.Length; i++) outArr[i] = f(items[i]);
        return outArr;
    }

    private static string[] AsStrArrayFp(JsonVal v) => MapArrFp(AsArrFp(v), AsStrFp);
    private static int[] AsIntArrayFp(JsonVal v) => MapArrFp(AsArrFp(v), DecodeIntFp);

    private static TypeRef ParseTypeRefFp(JsonVal j)
    {
        if (j is JStr s) return new RefStatic(PrimByName(s.Value));
        var o = AsObjFp(j);
        if (!o.TryGetValue("type", out var tVal))
        {
            if (o.TryGetValue("TypeVar", out var tv)) return new RefStatic(new TTypeVar(DecodeStrLitFp(tv)));
            throw new InvalidOperationException("Bad typeRef");
        }
        string t = AsStrFp(tVal);
        return t switch
        {
            "Int" or "Number" or "String" or "Char" or "Boolean" or "Unit" or "Any" => new RefStatic(PrimByName(t)),
            "TypeVar" => new RefStatic(new TTypeVar(DecodeStrLitFp(o["name"]))),
            "TypeLevelString" => new RefStatic(new TTypeLevelString(DecodeStrLitFp(o["value"]))),
            "Adt" => ParseAdtRefFp(o),
            "TypeApp" => new RefTypeApp(DecodeIntFp(o["constructor"]), AsIntArrayFp(o["args"])),
            "Func" => new RefFunc(AsIntArrayFp(o["args"]), DecodeIntFp(o["ret"])),
            "Array" => new RefArray(DecodeIntFp(o["element"])),
            "Record" => new RefRecord(DecodeIntFp(o["row"])),
            "Row" => ParseRowRefFp(o),
            "ForAll" => new RefForAll(AsStrArrayFp(o["vars"]), DecodeIntFp(o["body"])),
            "TypeLam" => new RefTypeLam(AsStrArrayFp(o["vars"]), DecodeIntFp(o["body"])),
            "ConstrainedType" => new RefConstrained(
                MapArrFp(AsArrFp(o["constraints"]), c => { var co = AsObjFp(c); return new RefConstraint(AsStrArrayFp(co["fqn"]), AsIntArrayFp(co["args"])); }),
                DecodeIntFp(o["body"])),
            _ => throw new InvalidOperationException("Bad typeRef: " + t)
        };
    }

    private static RefAdt ParseAdtRefFp(IReadOnlyDictionary<string, JsonVal> o)
    {
        string[] fqn = AsStrArrayFp(o["fqn"]);
        return new RefAdt(string.Join('.', fqn), fqn, AsIntArrayFp(o["args"]));
    }

    private static RefRow ParseRowRefFp(IReadOnlyDictionary<string, JsonVal> o)
    {
        var fields = MapArrFp(AsArrFp(o["fields"]), f => { var fo = AsObjFp(f); return new RefRowField(DecodeStrLitFp(fo["label"]), DecodeIntFp(fo["type"])); });
        int? tail = (o.TryGetValue("tail", out var tv) && tv is not JNull) ? DecodeIntFp(tv) : null;
        return new RefRow(fields, tail);
    }

    private static SourceUsage? DecodeUsageFp(string modName, IReadOnlyDictionary<string, JsonVal> obj)
    {
        BindingUsage? bu = null;
        if (obj.TryGetValue("bindingUsage", out var buVal) && buVal is not JNull)
        {
            var bo = AsObjFp(buVal);
            int bid = DecodeIntFp(bo["bindingId"]);
            int? maxUses = null;
            if (bo.TryGetValue("maxUses", out var muVal) && muVal is not JNull)
            {
                double mv = AsNumFp(muVal);
                if (Math.Floor(mv) != mv || mv < 0) throw new InvalidOperationException("maxUses");
                maxUses = mv <= 2147483647.0 ? (int)mv : null;
            }
            bool? esc = (bo.TryGetValue("hasEscapingUseContext", out var escVal) && escVal is not JNull) ? AsBoolFp(escVal) : null;
            bu = new BindingUsage(new BindingId(modName, bid), maxUses, esc);
        }
        VariableUse? vu = null;
        if (obj.TryGetValue("variableUse", out var vuVal) && vuVal is not JNull)
        {
            var vo = AsObjFp(vuVal);
            int bid = DecodeIntFp(vo["bindingId"]);
            bool? llu = null;
            if (vo.TryGetValue("lastLocalUse", out var lluVal) && lluVal is not JNull)
            {
                if (!AsBoolFp(lluVal)) throw new InvalidOperationException("lastLocalUse");
                llu = true;
            }
            vu = new VariableUse(new BindingId(modName, bid), llu);
        }
        return (bu is null && vu is null) ? null : new SourceUsage(bu, vu);
    }

    private static TastMeta? DecodeMetaFp(JsonVal? m)
    {
        if (m is null || m is JNull) return null;
        var mo = AsObjFp(m);
        string mt = AsStrFp(mo["metaType"]);
        return mt == "IsConstructor"
            ? new MetaIsConstructor(AsStrFp(mo["constructorType"]), AsStrArrayFp(mo["identifiers"]))
            : new MetaSimple(mt);
    }

    private static TastAnn DecodeAnnFp(string modName, TastType[] tt, JsonVal v, bool withUsage)
    {
        var o = AsObjFp(v);
        TastMeta? meta = o.TryGetValue("meta", out var mv) ? DecodeMetaFp(mv) : null;
        TastType? ty = null;
        if (o.TryGetValue("type", out var tv) && tv is not JNull)
        {
            int tid = DecodeIntFp(tv);
            if (tid >= 0 && tid < tt.Length) ty = tt[tid];
        }
        return new TastAnn(EmptySpan, meta, ty, withUsage ? DecodeUsageFp(modName, o) : null);
    }

    private static TastQual DecodeQualFp(JsonVal v)
    {
        var o = AsObjFp(v);
        string? mod = (o.TryGetValue("moduleName", out var mn) && mn is not JNull) ? string.Join('.', AsStrArrayFp(mn)) : null;
        return new TastQual(mod, AsStrFp(o["identifier"]));
    }

    private static TastModule DecodeModuleFp(JsonVal root)
    {
        var obj = AsObjFp(root);
        TastType[] tt = (obj.TryGetValue("typeTable", out var ttVal) && ttVal is not JNull)
            ? ResolveTypeTable(MapArrFp(AsArrFp(ttVal), ParseTypeRefFp))
            : Array.Empty<TastType>();

        string name = string.Join('.', AsStrArrayFp(obj["moduleName"]));
        string path = AsStrFp(obj["modulePath"]);
        var sp = AsObjFp(obj["sourceSpan"]);
        var spStart = AsArrFp(sp["start"]);
        var spEnd = AsArrFp(sp["end"]);
        var span = new TastSpan(path, new TastPos(DecodeIntFp(spStart[0]), DecodeIntFp(spStart[1])), new TastPos(DecodeIntFp(spEnd[0]), DecodeIntFp(spEnd[1])));

        Func<JsonVal, TastAnn> decAnn = a => DecodeAnnFp(name, tt, a, true);

        TastLit<T> DecLit<T>(Func<JsonVal, T> dec, JsonVal litVal)
        {
            var lo = AsObjFp(litVal);
            string lt = AsStrFp(lo["literalType"]);
            return lt switch
            {
                "IntLiteral" => new LitInt<T>(DecodeIntFp(lo["value"])),
                "NumberLiteral" => new LitNumber<T>(AsNumFp(lo["value"])),
                "StringLiteral" => new LitString<T>(DecodeStrLitFp(lo["value"])),
                "CharLiteral" => new LitChar<T>(AsStrFp(lo["value"])),
                "BooleanLiteral" => new LitBoolean<T>(AsBoolFp(lo["value"])),
                "ArrayLiteral" => new LitArray<T>(MapArrFp(AsArrFp(lo["value"]), dec)),
                "ObjectLiteral" => new LitRecord<T>(MapArrFp(AsArrFp(lo["value"]), kv => { var pair = AsArrFp(kv); return new LitProp<T>(DecodeStrLitFp(pair[0]), dec(pair[1])); })),
                _ => throw new InvalidOperationException("Bad literal: " + lt)
            };
        }

        TastBinder DecBinder(JsonVal bv)
        {
            var bo = AsObjFp(bv);
            var ann = decAnn(bo["annotation"]);
            string bt = AsStrFp(bo["binderType"]);
            return bt switch
            {
                "NullBinder" => new BinderNull(ann),
                "VarBinder" => new BinderVar(ann, AsStrFp(bo["identifier"])),
                "LiteralBinder" => new BinderLit(ann, DecLit(DecBinder, bo["literal"])),
                "ConstructorBinder" => new BinderConstructor(
                    ann,
                    DecodeQualFp(bo["typeName"]),
                    DecodeQualFp(bo.TryGetValue("name", out var cn) && cn is not JNull ? cn : bo["constructorName"]),
                    MapArrFp(AsArrFp(bo["binders"]), DecBinder)),
                "NamedBinder" => new BinderNamed(ann, AsStrFp(bo["identifier"]), DecBinder(bo["binder"])),
                _ => throw new InvalidOperationException("Bad binder: " + bt)
            };
        }

        TastBind DecBind(JsonVal bv)
        {
            var bo = AsObjFp(bv);
            if (AsStrFp(bo["bindType"]) == "NonRec")
                return new BindNonRec(new TastBinding(decAnn(bo["annotation"]), AsStrFp(bo["identifier"]), DecExpr(bo["expression"])));
            return new BindRec(MapArrFp(AsArrFp(bo["binds"]), item => { var io = AsObjFp(item); return new TastBinding(decAnn(io["annotation"]), AsStrFp(io["identifier"]), DecExpr(io["expression"])); }));
        }

        TastExpr DecExpr(JsonVal ev)
        {
            var eo = AsObjFp(ev);
            var ann = decAnn(eo["annotation"]);
            string et = AsStrFp(eo["type"]);
            switch (et)
            {
                case "Var": return new ExprVar(ann, DecodeQualFp(eo["value"]));
                case "Literal": return new ExprLit(ann, DecLit(DecExpr, eo["value"]));
                case "Constructor":
                {
                    var fsVal = eo.TryGetValue("fields", out var fv) && fv is not JNull ? fv : eo["fieldNames"];
                    var ctVal = eo.TryGetValue("name", out var cv) && cv is not JNull ? cv : eo["constructorName"];
                    return new ExprConstructor(ann, AsStrFp(eo["typeName"]), AsStrFp(ctVal), MapArrFp(AsArrFp(fsVal), DecodeStrLitFp));
                }
                case "Accessor": return new ExprAccessor(ann, DecExpr(eo["expression"]), DecodeStrLitFp(eo["fieldName"]));
                case "ObjectUpdate":
                    return new ExprUpdate(ann, DecExpr(eo["expression"]), MapArrFp(AsArrFp(eo["updates"]), kv => { var pair = AsArrFp(kv); return new LitProp<TastExpr>(DecodeStrLitFp(pair[0]), DecExpr(pair[1])); }));
                case "Abs": return new ExprAbs(ann, AsStrFp(eo["argument"]), DecExpr(eo["body"]));
                case "App": return new ExprApp(ann, DecExpr(eo["abstraction"]), DecExpr(eo["argument"]));
                case "TypeApp": return new ExprTypeApp(ann, DecExpr(eo["expression"]), tt[DecodeIntFp(eo["typeArgument"])]);
                case "Case":
                    return new ExprCase(
                        ann,
                        MapArrFp(AsArrFp(eo["caseExpressions"]), DecExpr),
                        MapArrFp(AsArrFp(eo["caseAlternatives"]), altVal =>
                        {
                            var ao = AsObjFp(altVal);
                            var bs = MapArrFp(AsArrFp(ao["binders"]), DecBinder);
                            bool isGuarded = ao.TryGetValue("isGuarded", out var ig) && ig is JBool jb && jb.Value;
                            TastCaseGuard guard = isGuarded
                                ? new GuardGuarded(MapArrFp(AsArrFp(ao["expressions"]), gVal => { var go = AsObjFp(gVal); return new TastGuard(DecExpr(go["guard"]), DecExpr(go["expression"])); }))
                                : new GuardUnconditional(DecExpr(ao["expression"]));
                            return new TastCaseAlt(bs, guard);
                        }));
                case "Let": return new ExprLet(ann, MapArrFp(AsArrFp(eo["binds"]), DecBind), DecExpr(eo["expression"]));
                default: throw new InvalidOperationException("Bad expr: " + et);
            }
        }

        var imports = MapArrFp(AsArrFp(obj["imports"]), imVal => { var io = AsObjFp(imVal); return new TastImport(decAnn(io["annotation"]), string.Join('.', AsStrArrayFp(io["moduleName"]))); });
        var exports = AsStrArrayFp(obj["exports"]);

        var reExpObj = AsObjFp(obj["reExports"]);
        var reExpKeys = new List<string>(reExpObj.Keys);
        reExpKeys.Sort(StringComparer.Ordinal);
        var reExportsList = new List<TastReExport>();
        foreach (var mn in reExpKeys)
        {
            foreach (var ident in AsArrFp(reExpObj[mn])) reExportsList.Add(new TastReExport(mn, AsStrFp(ident)));
        }

        var dataDecls = (obj.TryGetValue("dataDecls", out var ddVal) && ddVal is not JNull)
            ? MapArrFp(AsArrFp(ddVal), dVal =>
            {
                var dObj = AsObjFp(dVal);
                string dName = AsStrFp(dObj.TryGetValue("name", out var nv) && nv is not JNull ? nv : dObj["typeName"]);
                string[] vars = dObj.TryGetValue("vars", out var vv) && vv is not JNull ? AsStrArrayFp(vv) : (dObj.TryGetValue("typeVars", out var tvv) && tvv is not JNull ? AsStrArrayFp(tvv) : Array.Empty<string>());
                var ctors = MapArrFp(AsArrFp(dObj["constructors"]), cVal =>
                {
                    var co = AsObjFp(cVal);
                    string cName = AsStrFp(co.TryGetValue("name", out var cnv) && cnv is not JNull ? cnv : co["constructorName"]);
                    var fIds = AsIntArrayFp(co.TryGetValue("fields", out var cfv) && cfv is not JNull ? cfv : co["fieldTypes"]);
                    var fTys = new TastType[fIds.Length];
                    for (int i = 0; i < fIds.Length; i++) fTys[i] = tt[fIds[i]];
                    return new TastDataCtor(cName, fTys);
                });
                return new TastDataDecl(dName, vars, ctors);
            }) : Array.Empty<TastDataDecl>();

        var classDecls = (obj.TryGetValue("classDecls", out var cdVal) && cdVal is not JNull)
            ? MapArrFp(AsArrFp(cdVal), cVal =>
            {
                var co = AsObjFp(cVal);
                string cName = AsStrFp(co["name"]);
                string[] vars = co.TryGetValue("vars", out var vv) && vv is not JNull ? AsStrArrayFp(vv) : Array.Empty<string>();
                var scs = MapArrFp(AsArrFp(co["superclasses"]), sVal =>
                {
                    var so = AsObjFp(sVal);
                    var aIds = AsIntArrayFp(so["args"]);
                    var aTys = new TastType[aIds.Length];
                    for (int i = 0; i < aIds.Length; i++) aTys[i] = tt[aIds[i]];
                    return new TConstraint(AsStrArrayFp(so["fqn"]), aTys);
                });
                var ms = MapArrFp(AsArrFp(co["methods"]), mVal => { var mo = AsObjFp(mVal); return new TastMethod(AsStrFp(mo["name"]), tt[DecodeIntFp(mo["type"])]); });
                return new TastClassDecl(cName, vars, scs, ms);
            }) : Array.Empty<TastClassDecl>();

        var decls = MapArrFp(AsArrFp(obj["decls"]), DecBind);

        IReadOnlyDictionary<string, JsonVal>? fAnns = (obj.TryGetValue("foreignAnnotations", out var faVal) && faVal is not JNull) ? AsObjFp(faVal) : null;
        var foreignArr = MapArrFp(AsArrFp(obj["foreign"]), identVal =>
        {
            string ident = AsStrFp(identVal);
            TastType? fTy = (fAnns is not null && fAnns.TryGetValue(ident, out var fan)) ? DecodeAnnFp(name, tt, fan, false).Type : null;
            return new TastForeign(ident, fTy);
        });
        Array.Sort(foreignArr, static (a, b) => string.CompareOrdinal(a.Id, b.Id));

        var comments = MapArrFp(AsArrFp(obj["comments"]), cVal =>
        {
            var co = AsObjFp(cVal);
            if (co.TryGetValue("LineComment", out var lc)) return new TastComment("LineComment", AsStrFp(lc));
            return new TastComment("BlockComment", AsStrFp(co["BlockComment"]));
        });

        return new TastModule(name, path, span, imports, exports, reExportsList.ToArray(), dataDecls, classDecls, decls, foreignArr, comments);
    }

    private static TastModule DecodeTextFp(string text) => DecodeModuleFp(ParseFp(text));

    // -------------------------------------------------------------------------
    // Imperative C# FFI: flat-array UTF-16 DOM + direct streaming CoreFn/TAST parser
    // -------------------------------------------------------------------------
    private enum ImpKind : byte { Null, Bool, Number, String, Array, Object }

    private struct ImpProp
    {
        public string Key;
        public ImpNode Value;
    }

    private struct ImpNode
    {
        public ImpKind Kind;
        public bool BoolVal;
        public double NumVal;
        public string? StrVal;
        public ImpNode[]? ArrVal;
        public ImpProp[]? ObjVal;
    }

    private ref struct ImpReader
    {
        private readonly ReadOnlySpan<char> _src;
        private readonly string _str;
        public int Pos;

        public ImpReader(string src, int pos = 0)
        {
            _src = src.AsSpan();
            _str = src;
            Pos = pos;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public void SkipWs()
        {
            var s = _src;
            int p = Pos;
            int len = s.Length;
            while (p < len)
            {
                char c = s[p];
                if (c == ' ' || c == '\t' || c == '\n' || c == '\r') p++;
                else break;
            }
            Pos = p;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public char Peek() => _src[Pos];

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public void ExpectChar(char expected)
        {
            if (Pos >= _src.Length || _src[Pos] != expected) throw new FormatException($"Expected '{expected}'");
            Pos++;
        }

        private int ParseHex4()
        {
            if (Pos + 4 > _src.Length) throw new FormatException("Truncated unicode escape");
            int val = 0;
            for (int i = 0; i < 4; i++)
            {
                char c = _src[Pos + i];
                int d = c >= '0' && c <= '9' ? c - '0'
                      : c >= 'a' && c <= 'f' ? c - 'a' + 10
                      : c >= 'A' && c <= 'F' ? c - 'A' + 10
                      : throw new FormatException("Invalid hex digit");
                val = (val << 4) | d;
            }
            Pos += 4;
            return val;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public ReadOnlySpan<char> ReadKeySpan(out string? escaped)
        {
            var s = _src;
            int p = Pos;
            if (p >= s.Length || s[p] != '"') throw new FormatException("Expected key");
            p++;
            int start = p;
            int len = s.Length;
            while (p < len)
            {
                char c = s[p];
                if (c == '"') { Pos = p + 1; escaped = null; return s.Slice(start, p - start); }
                if (c == '\\') { escaped = ReadString(); return escaped.AsSpan(); }
                p++;
            }
            throw new FormatException("Unterminated key");
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public string ReadString()
        {
            var s = _src;
            int p = Pos;
            if (p >= s.Length || s[p] != '"') throw new FormatException("Expected string");
            p++;
            int start = p;
            int len = s.Length;
            while (p < len)
            {
                char c = s[p];
                if (c == '"') { string plain = _str.Substring(start, p - start); Pos = p + 1; return plain; }
                if (c == '\\') break;
                if (c < 0x20) throw new FormatException("Unescaped control char");
                p++;
            }
            var sb = new StringBuilder(p - start + 16);
            sb.Append(_str, start, p - start);
            Pos = p;
            while (Pos < len)
            {
                char c = s[Pos];
                if (c == '"') { Pos++; return sb.ToString(); }
                if (c == '\\')
                {
                    Pos++;
                    if (Pos >= len) throw new FormatException("Unterminated escape");
                    char esc = s[Pos++];
                    switch (esc)
                    {
                        case '"': sb.Append('"'); break;
                        case '\\': sb.Append('\\'); break;
                        case '/': sb.Append('/'); break;
                        case 'b': sb.Append('\b'); break;
                        case 'f': sb.Append('\f'); break;
                        case 'n': sb.Append('\n'); break;
                        case 'r': sb.Append('\r'); break;
                        case 't': sb.Append('\t'); break;
                        case 'u': sb.Append((char)ParseHex4()); break;
                        default: throw new FormatException("Invalid escape");
                    }
                }
                else if (c < 0x20) throw new FormatException("Unescaped control char");
                else
                {
                    int segStart = Pos;
                    while (Pos < len) { char k = s[Pos]; if (k == '"' || k == '\\' || k < 0x20) break; Pos++; }
                    sb.Append(_str, segStart, Pos - segStart);
                }
            }
            throw new FormatException("Unterminated string");
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public double ReadNumber()
        {
            var s = _src;
            int p = Pos;
            int len = s.Length;
            int start = p;
            bool neg = false;
            if (p < len && s[p] == '-') { neg = true; p++; }
            if (p >= len || s[p] < '0' || s[p] > '9') throw new FormatException("Invalid number");
            int acc = 0, digits = 0;
            if (s[p] == '0') { p++; digits = 1; }
            else
            {
                while (p < len)
                {
                    char c = s[p];
                    if (c < '0' || c > '9') break;
                    if (digits < 9) acc = acc * 10 + (c - '0');
                    digits++;
                    p++;
                }
            }
            if (digits <= 9 && (p >= len || (s[p] != '.' && s[p] != 'e' && s[p] != 'E')))
            {
                Pos = p;
                return neg ? -acc : acc;
            }
            if (p < len && s[p] == '.')
            {
                p++;
                if (p >= len || s[p] < '0' || s[p] > '9') throw new FormatException("Invalid fraction");
                while (p < len && s[p] >= '0' && s[p] <= '9') p++;
            }
            if (p < len && (s[p] == 'e' || s[p] == 'E'))
            {
                p++;
                if (p < len && (s[p] == '+' || s[p] == '-')) p++;
                if (p >= len || s[p] < '0' || s[p] > '9') throw new FormatException("Invalid exponent");
                while (p < len && s[p] >= '0' && s[p] <= '9') p++;
            }
            Pos = p;
            double d = double.Parse(s.Slice(start, p - start), NumberStyles.Float, CultureInfo.InvariantCulture);
            if (!double.IsFinite(d)) throw new FormatException("Non-finite number");
            return d;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public int ReadInt()
        {
            var s = _src;
            int p = Pos;
            int len = s.Length;
            bool neg = false;
            if (p < len && s[p] == '-') { neg = true; p++; }
            if (p >= len || s[p] < '0' || s[p] > '9') throw new FormatException("Int");
            int acc = 0, digits = 0;
            if (s[p] == '0') { p++; digits = 1; }
            else
            {
                while (p < len)
                {
                    char c = s[p];
                    if (c < '0' || c > '9') break;
                    if (digits < 9) acc = acc * 10 + (c - '0');
                    digits++;
                    p++;
                }
            }
            if (digits <= 9 && (p >= len || (s[p] != '.' && s[p] != 'e' && s[p] != 'E')))
            {
                Pos = p;
                return neg ? -acc : acc;
            }
            double d = ReadNumber();
            if (d == 2147483648.0) return int.MinValue;
            if (Math.Floor(d) != d || d < -2147483648.0 || d > 2147483647.0) throw new InvalidOperationException("Int");
            return (int)d;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public bool ReadBool()
        {
            if (Pos + 4 <= _src.Length && _src.Slice(Pos, 4).SequenceEqual("true".AsSpan())) { Pos += 4; return true; }
            if (Pos + 5 <= _src.Length && _src.Slice(Pos, 5).SequenceEqual("false".AsSpan())) { Pos += 5; return false; }
            throw new FormatException("Bool");
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        public bool TryReadNull()
        {
            if (Pos + 4 <= _src.Length && _src.Slice(Pos, 4).SequenceEqual("null".AsSpan())) { Pos += 4; return true; }
            return false;
        }

        public void SkipString()
        {
            var s = _src;
            int p = Pos;
            if (p >= s.Length || s[p] != '"') throw new FormatException("Expected string");
            p++;
            int len = s.Length;
            while (p < len)
            {
                char c = s[p++];
                if (c == '"') { Pos = p; return; }
                if (c == '\\') { if (p < len) p++; }
            }
            throw new FormatException("Unterminated string");
        }

        public void SkipValue()
        {
            SkipWs();
            var s = _src;
            int len = s.Length;
            if (Pos >= len) throw new FormatException("EOF");
            char c = s[Pos];
            if (c == '"') { SkipString(); return; }
            if (c == '{' || c == '[')
            {
                int depth = 1;
                Pos++;
                while (Pos < len && depth > 0)
                {
                    char k = s[Pos++];
                    if (k == '"')
                    {
                        while (Pos < len)
                        {
                            char sc = s[Pos++];
                            if (sc == '"') break;
                            if (sc == '\\' && Pos < len) Pos++;
                        }
                    }
                    else if (k == '{' || k == '[') depth++;
                    else if (k == '}' || k == ']') depth--;
                }
                if (depth != 0) throw new FormatException("Unterminated container");
                return;
            }
            if (c == 't') { Pos += 4; return; }
            if (c == 'f') { Pos += 5; return; }
            if (c == 'n') { Pos += 4; return; }
            ReadNumber();
        }

        public ImpNode ReadNode()
        {
            SkipWs();
            if (Pos >= _src.Length) throw new FormatException("EOF");
            char c = _src[Pos];
            if (c == '"') return new ImpNode { Kind = ImpKind.String, StrVal = ReadString() };
            if (c == '{')
            {
                Pos++; SkipWs();
                if (Pos < _src.Length && _src[Pos] == '}') { Pos++; return new ImpNode { Kind = ImpKind.Object, ObjVal = Array.Empty<ImpProp>() }; }
                var list = new List<ImpProp>(8);
                while (true)
                {
                    SkipWs();
                    string k = ReadString();
                    SkipWs(); ExpectChar(':');
                    list.Add(new ImpProp { Key = k, Value = ReadNode() });
                    SkipWs();
                    if (_src[Pos] == ',') Pos++;
                    else if (_src[Pos] == '}') { Pos++; return new ImpNode { Kind = ImpKind.Object, ObjVal = list.ToArray() }; }
                    else throw new FormatException("Expected ',' or '}'");
                }
            }
            if (c == '[')
            {
                Pos++; SkipWs();
                if (Pos < _src.Length && _src[Pos] == ']') { Pos++; return new ImpNode { Kind = ImpKind.Array, ArrVal = Array.Empty<ImpNode>() }; }
                var list = new List<ImpNode>(8);
                while (true)
                {
                    list.Add(ReadNode());
                    SkipWs();
                    if (_src[Pos] == ',') Pos++;
                    else if (_src[Pos] == ']') { Pos++; return new ImpNode { Kind = ImpKind.Array, ArrVal = list.ToArray() }; }
                    else throw new FormatException("Expected ',' or ']'");
                }
            }
            if (c == '-' || (c >= '0' && c <= '9')) return new ImpNode { Kind = ImpKind.Number, NumVal = ReadNumber() };
            if (c == 't') { Pos += 4; return new ImpNode { Kind = ImpKind.Bool, BoolVal = true }; }
            if (c == 'f') { Pos += 5; return new ImpNode { Kind = ImpKind.Bool, BoolVal = false }; }
            if (c == 'n') { Pos += 4; return new ImpNode { Kind = ImpKind.Null }; }
            throw new FormatException("Unexpected char");
        }

        // Direct streaming helpers for CoreFn/TAST
        public string ReadStrLit()
        {
            SkipWs();
            if (_src[Pos] == '"') return ReadString();
            ExpectChar('['); SkipWs();
            var sb = new StringBuilder();
            if (_src[Pos] == ']') { Pos++; return string.Empty; }
            while (true)
            {
                SkipWs();
                int cp = ReadInt();
                if (cp > 0xFFFF) sb.Append(char.ConvertFromUtf32(cp));
                else sb.Append((char)cp);
                SkipWs();
                if (_src[Pos] == ',') Pos++;
                else if (_src[Pos] == ']') { Pos++; return sb.ToString(); }
                else throw new FormatException("StrLit");
            }
        }

        public string[] ReadStrArray()
        {
            SkipWs(); ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return Array.Empty<string>(); }
            var list = new List<string>(4);
            while (true)
            {
                SkipWs(); list.Add(ReadString()); SkipWs();
                if (_src[Pos] == ',') Pos++;
                else if (_src[Pos] == ']') { Pos++; return list.ToArray(); }
                else throw new FormatException("StrArray");
            }
        }

        public string[] ReadStrLitArray()
        {
            SkipWs(); ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return Array.Empty<string>(); }
            var list = new List<string>(4);
            while (true)
            {
                list.Add(ReadStrLit()); SkipWs();
                if (_src[Pos] == ',') Pos++;
                else if (_src[Pos] == ']') { Pos++; return list.ToArray(); }
                else throw new FormatException("StrLitArray");
            }
        }

        public int[] ReadIntArray()
        {
            SkipWs(); ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return Array.Empty<int>(); }
            var list = new List<int>(4);
            while (true)
            {
                SkipWs(); list.Add(ReadInt()); SkipWs();
                if (_src[Pos] == ',') Pos++;
                else if (_src[Pos] == ']') { Pos++; return list.ToArray(); }
                else throw new FormatException("IntArray");
            }
        }

        public string ReadModuleName()
        {
            SkipWs(); ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return string.Empty; }
            string first = ReadString();
            SkipWs();
            if (_src[Pos] == ']') { Pos++; return first; }
            var sb = new StringBuilder(32);
            sb.Append(first);
            while (_src[Pos] == ',')
            {
                Pos++; SkipWs();
                sb.Append('.');
                sb.Append(ReadString());
                SkipWs();
            }
            ExpectChar(']');
            return sb.ToString();
        }

        public TypeRef ReadTypeRef()
        {
            SkipWs();
            if (_src[Pos] == '"') return new RefStatic(PrimByName(ReadString()));
            ExpectChar('{'); SkipWs();
            string? typeKind = null, legacyTv = null, fName = null, fValue = null;
            string[]? fFqn = null, fVars = null;
            int[]? fArgs = null;
            int fCtor = 0, fRet = 0, fEl = 0, fRow = 0, fBody = 0;
            int? fTail = null;
            RefRowField[]? fFields = null;
            RefConstraint[]? fConstraints = null;

            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs();
                    var k = ReadKeySpan(out _);
                    SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("type".AsSpan())) typeKind = ReadString();
                    else if (k.SequenceEqual("TypeVar".AsSpan())) legacyTv = ReadStrLit();
                    else if (k.SequenceEqual("name".AsSpan())) fName = ReadStrLit();
                    else if (k.SequenceEqual("value".AsSpan())) fValue = ReadStrLit();
                    else if (k.SequenceEqual("fqn".AsSpan())) fFqn = ReadStrArray();
                    else if (k.SequenceEqual("args".AsSpan())) fArgs = ReadIntArray();
                    else if (k.SequenceEqual("constructor".AsSpan())) fCtor = ReadInt();
                    else if (k.SequenceEqual("ret".AsSpan())) fRet = ReadInt();
                    else if (k.SequenceEqual("element".AsSpan())) fEl = ReadInt();
                    else if (k.SequenceEqual("row".AsSpan())) fRow = ReadInt();
                    else if (k.SequenceEqual("vars".AsSpan())) fVars = ReadStrArray();
                    else if (k.SequenceEqual("body".AsSpan())) fBody = ReadInt();
                    else if (k.SequenceEqual("tail".AsSpan())) { if (!TryReadNull()) fTail = ReadInt(); }
                    else if (k.SequenceEqual("fields".AsSpan()))
                    {
                        ExpectChar('['); SkipWs();
                        if (_src[Pos] == ']') { Pos++; fFields = Array.Empty<RefRowField>(); }
                        else
                        {
                            var fl = new List<RefRowField>(4);
                            while (true)
                            {
                                SkipWs(); ExpectChar('{'); SkipWs();
                                string lbl = string.Empty; int tid = 0;
                                if (_src[Pos] != '}')
                                {
                                    while (true)
                                    {
                                        SkipWs(); var fk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                        if (fk.SequenceEqual("label".AsSpan())) lbl = ReadStrLit();
                                        else if (fk.SequenceEqual("type".AsSpan())) tid = ReadInt();
                                        else SkipValue();
                                        SkipWs();
                                        if (_src[Pos] == ',') Pos++; else break;
                                    }
                                }
                                ExpectChar('}');
                                fl.Add(new RefRowField(lbl, tid));
                                SkipWs();
                                if (_src[Pos] == ',') Pos++; else break;
                            }
                            ExpectChar(']');
                            fFields = fl.ToArray();
                        }
                    }
                    else if (k.SequenceEqual("constraints".AsSpan()))
                    {
                        ExpectChar('['); SkipWs();
                        if (_src[Pos] == ']') { Pos++; fConstraints = Array.Empty<RefConstraint>(); }
                        else
                        {
                            var cl = new List<RefConstraint>(2);
                            while (true)
                            {
                                SkipWs(); ExpectChar('{'); SkipWs();
                                string[] cfqn = Array.Empty<string>(); int[] cargs = Array.Empty<int>();
                                if (_src[Pos] != '}')
                                {
                                    while (true)
                                    {
                                        SkipWs(); var ck = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                        if (ck.SequenceEqual("fqn".AsSpan())) cfqn = ReadStrArray();
                                        else if (ck.SequenceEqual("args".AsSpan())) cargs = ReadIntArray();
                                        else SkipValue();
                                        SkipWs();
                                        if (_src[Pos] == ',') Pos++; else break;
                                    }
                                }
                                ExpectChar('}');
                                cl.Add(new RefConstraint(cfqn, cargs));
                                SkipWs();
                                if (_src[Pos] == ',') Pos++; else break;
                            }
                            ExpectChar(']');
                            fConstraints = cl.ToArray();
                        }
                    }
                    else SkipValue();

                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');

            if (typeKind is null)
            {
                if (legacyTv is not null) return new RefStatic(new TTypeVar(legacyTv));
                throw new InvalidOperationException("Bad typeRef");
            }
            return typeKind switch
            {
                "Int" => new RefStatic(TPrim.TInt),
                "Number" => new RefStatic(TPrim.TNumber),
                "String" => new RefStatic(TPrim.TString),
                "Char" => new RefStatic(TPrim.TChar),
                "Boolean" => new RefStatic(TPrim.TBoolean),
                "Unit" => new RefStatic(TPrim.TUnit),
                "Any" => new RefStatic(TPrim.TAny),
                "TypeVar" => new RefStatic(new TTypeVar(fName!)),
                "TypeLevelString" => new RefStatic(new TTypeLevelString(fValue!)),
                "Adt" => new RefAdt(string.Join('.', fFqn!), fFqn!, fArgs!),
                "TypeApp" => new RefTypeApp(fCtor, fArgs!),
                "Func" => new RefFunc(fArgs!, fRet),
                "Array" => new RefArray(fEl),
                "Record" => new RefRecord(fRow),
                "Row" => new RefRow(fFields ?? Array.Empty<RefRowField>(), fTail),
                "ForAll" => new RefForAll(fVars!, fBody),
                "TypeLam" => new RefTypeLam(fVars!, fBody),
                "ConstrainedType" => new RefConstrained(fConstraints ?? Array.Empty<RefConstraint>(), fBody),
                _ => throw new InvalidOperationException("Bad typeRef: " + typeKind)
            };
        }

        public TastMeta? ReadMeta()
        {
            SkipWs();
            if (TryReadNull()) return null;
            ExpectChar('{'); SkipWs();
            string mt = string.Empty, ct = string.Empty;
            string[]? ids = null;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("metaType".AsSpan())) mt = ReadString();
                    else if (k.SequenceEqual("constructorType".AsSpan())) ct = ReadString();
                    else if (k.SequenceEqual("identifiers".AsSpan())) ids = ReadStrArray();
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            return mt == "IsConstructor" ? new MetaIsConstructor(ct, ids ?? Array.Empty<string>()) : new MetaSimple(mt);
        }

        public TastAnn ReadAnn(string modName, TastType[] tt, bool withUsage)
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            TastMeta? meta = null;
            TastType? ty = null;
            BindingUsage? bu = null;
            VariableUse? vu = null;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("meta".AsSpan())) meta = ReadMeta();
                    else if (k.SequenceEqual("type".AsSpan()))
                    {
                        if (!TryReadNull())
                        {
                            int tid = ReadInt();
                            if (tid >= 0 && tid < tt.Length) ty = tt[tid];
                        }
                    }
                    else if (withUsage && k.SequenceEqual("bindingUsage".AsSpan()))
                    {
                        if (!TryReadNull())
                        {
                            ExpectChar('{'); SkipWs();
                            int bid = 0; int? maxUses = null; bool? esc = null;
                            if (_src[Pos] != '}')
                            {
                                while (true)
                                {
                                    SkipWs(); var bk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                    if (bk.SequenceEqual("bindingId".AsSpan())) bid = ReadInt();
                                    else if (bk.SequenceEqual("maxUses".AsSpan()))
                                    {
                                        if (!TryReadNull())
                                        {
                                            double mv = ReadNumber();
                                            if (Math.Floor(mv) != mv || mv < 0) throw new InvalidOperationException("maxUses");
                                            maxUses = mv <= 2147483647.0 ? (int)mv : null;
                                        }
                                    }
                                    else if (bk.SequenceEqual("hasEscapingUseContext".AsSpan()))
                                    {
                                        if (!TryReadNull()) esc = ReadBool();
                                    }
                                    else SkipValue();
                                    SkipWs();
                                    if (_src[Pos] == ',') Pos++; else break;
                                }
                            }
                            ExpectChar('}');
                            bu = new BindingUsage(new BindingId(modName, bid), maxUses, esc);
                        }
                    }
                    else if (withUsage && k.SequenceEqual("variableUse".AsSpan()))
                    {
                        if (!TryReadNull())
                        {
                            ExpectChar('{'); SkipWs();
                            int bid = 0; bool? llu = null;
                            if (_src[Pos] != '}')
                            {
                                while (true)
                                {
                                    SkipWs(); var vk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                    if (vk.SequenceEqual("bindingId".AsSpan())) bid = ReadInt();
                                    else if (vk.SequenceEqual("lastLocalUse".AsSpan()))
                                    {
                                        if (!TryReadNull()) { if (!ReadBool()) throw new InvalidOperationException("lastLocalUse"); llu = true; }
                                    }
                                    else SkipValue();
                                    SkipWs();
                                    if (_src[Pos] == ',') Pos++; else break;
                                }
                            }
                            ExpectChar('}');
                            vu = new VariableUse(new BindingId(modName, bid), llu);
                        }
                    }
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            SourceUsage? usage = (bu is null && vu is null) ? null : new SourceUsage(bu, vu);
            return new TastAnn(EmptySpan, meta, ty, usage);
        }

        public TastQual ReadQual()
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            string? mod = null; string id = string.Empty;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("moduleName".AsSpan())) { if (!TryReadNull()) mod = ReadModuleName(); }
                    else if (k.SequenceEqual("identifier".AsSpan())) id = ReadString();
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            return new TastQual(mod, id);
        }

        public TastLit<TastBinder> ReadBinderLit(string modName, TastType[] tt)
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            string lt = string.Empty; int valPos = -1;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("literalType".AsSpan())) lt = ReadString();
                    else if (k.SequenceEqual("value".AsSpan())) { valPos = Pos; SkipValue(); }
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            int endPos = Pos;
            Pos = valPos;
            TastLit<TastBinder> result = lt switch
            {
                "IntLiteral" => new LitInt<TastBinder>(ReadInt()),
                "NumberLiteral" => new LitNumber<TastBinder>(ReadNumber()),
                "StringLiteral" => new LitString<TastBinder>(ReadStrLit()),
                "CharLiteral" => new LitChar<TastBinder>(ReadString()),
                "BooleanLiteral" => new LitBoolean<TastBinder>(ReadBool()),
                "ArrayLiteral" => ReadBinderArrayLit(modName, tt),
                "ObjectLiteral" => ReadBinderObjLit(modName, tt),
                _ => throw new InvalidOperationException("Bad literal: " + lt)
            };
            Pos = endPos;
            return result;
        }

        private LitArray<TastBinder> ReadBinderArrayLit(string modName, TastType[] tt)
        {
            ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return new LitArray<TastBinder>(Array.Empty<TastBinder>()); }
            var list = new List<TastBinder>(4);
            while (true)
            {
                list.Add(ReadBinder(modName, tt)); SkipWs();
                if (_src[Pos] == ',') Pos++; else break;
            }
            ExpectChar(']');
            return new LitArray<TastBinder>(list.ToArray());
        }

        private LitRecord<TastBinder> ReadBinderObjLit(string modName, TastType[] tt)
        {
            ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return new LitRecord<TastBinder>(Array.Empty<LitProp<TastBinder>>()); }
            var list = new List<LitProp<TastBinder>>(4);
            while (true)
            {
                SkipWs(); ExpectChar('[');
                string k = ReadStrLit();
                SkipWs(); ExpectChar(',');
                var v = ReadBinder(modName, tt);
                SkipWs(); ExpectChar(']');
                list.Add(new LitProp<TastBinder>(k, v));
                SkipWs();
                if (_src[Pos] == ',') Pos++; else break;
            }
            ExpectChar(']');
            return new LitRecord<TastBinder>(list.ToArray());
        }

        public TastLit<TastExpr> ReadExprLit(string modName, TastType[] tt)
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            string lt = string.Empty; int valPos = -1;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("literalType".AsSpan())) lt = ReadString();
                    else if (k.SequenceEqual("value".AsSpan())) { valPos = Pos; SkipValue(); }
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            int endPos = Pos;
            Pos = valPos;
            TastLit<TastExpr> result = lt switch
            {
                "IntLiteral" => new LitInt<TastExpr>(ReadInt()),
                "NumberLiteral" => new LitNumber<TastExpr>(ReadNumber()),
                "StringLiteral" => new LitString<TastExpr>(ReadStrLit()),
                "CharLiteral" => new LitChar<TastExpr>(ReadString()),
                "BooleanLiteral" => new LitBoolean<TastExpr>(ReadBool()),
                "ArrayLiteral" => ReadExprArrayLit(modName, tt),
                "ObjectLiteral" => ReadExprObjLit(modName, tt),
                _ => throw new InvalidOperationException("Bad literal: " + lt)
            };
            Pos = endPos;
            return result;
        }

        private LitArray<TastExpr> ReadExprArrayLit(string modName, TastType[] tt)
        {
            ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return new LitArray<TastExpr>(Array.Empty<TastExpr>()); }
            var list = new List<TastExpr>(4);
            while (true)
            {
                list.Add(ReadExpr(modName, tt)); SkipWs();
                if (_src[Pos] == ',') Pos++; else break;
            }
            ExpectChar(']');
            return new LitArray<TastExpr>(list.ToArray());
        }

        private LitRecord<TastExpr> ReadExprObjLit(string modName, TastType[] tt)
        {
            ExpectChar('['); SkipWs();
            if (_src[Pos] == ']') { Pos++; return new LitRecord<TastExpr>(Array.Empty<LitProp<TastExpr>>()); }
            var list = new List<LitProp<TastExpr>>(4);
            while (true)
            {
                SkipWs(); ExpectChar('[');
                string k = ReadStrLit();
                SkipWs(); ExpectChar(',');
                var v = ReadExpr(modName, tt);
                SkipWs(); ExpectChar(']');
                list.Add(new LitProp<TastExpr>(k, v));
                SkipWs();
                if (_src[Pos] == ',') Pos++; else break;
            }
            ExpectChar(']');
            return new LitRecord<TastExpr>(list.ToArray());
        }

        public TastBinder ReadBinder(string modName, TastType[] tt)
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            TastAnn? ann = null;
            string bt = string.Empty, ident = string.Empty;
            TastLit<TastBinder>? lit = null;
            TastQual? tyName = null, ctName = null, nameAlt = null;
            TastBinder[]? binders = null;
            TastBinder? inner = null;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("annotation".AsSpan())) ann = ReadAnn(modName, tt, true);
                    else if (k.SequenceEqual("binderType".AsSpan())) bt = ReadString();
                    else if (k.SequenceEqual("identifier".AsSpan())) ident = ReadString();
                    else if (k.SequenceEqual("literal".AsSpan())) lit = ReadBinderLit(modName, tt);
                    else if (k.SequenceEqual("typeName".AsSpan())) tyName = ReadQual();
                    else if (k.SequenceEqual("constructorName".AsSpan())) ctName = ReadQual();
                    else if (k.SequenceEqual("name".AsSpan())) { if (!TryReadNull()) nameAlt = ReadQual(); }
                    else if (k.SequenceEqual("binders".AsSpan()))
                    {
                        ExpectChar('['); SkipWs();
                        if (_src[Pos] == ']') { Pos++; binders = Array.Empty<TastBinder>(); }
                        else
                        {
                            var bl = new List<TastBinder>(4);
                            while (true) { bl.Add(ReadBinder(modName, tt)); SkipWs(); if (_src[Pos] == ',') Pos++; else break; }
                            ExpectChar(']');
                            binders = bl.ToArray();
                        }
                    }
                    else if (k.SequenceEqual("binder".AsSpan())) inner = ReadBinder(modName, tt);
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            return bt switch
            {
                "NullBinder" => new BinderNull(ann!),
                "VarBinder" => new BinderVar(ann!, ident),
                "LiteralBinder" => new BinderLit(ann!, lit!),
                "ConstructorBinder" => new BinderConstructor(ann!, tyName!, nameAlt ?? ctName!, binders ?? Array.Empty<TastBinder>()),
                "NamedBinder" => new BinderNamed(ann!, ident, inner!),
                _ => throw new InvalidOperationException("Bad binder: " + bt)
            };
        }

        public TastBind ReadBind(string modName, TastType[] tt)
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            string bt = string.Empty, ident = string.Empty;
            TastAnn? ann = null;
            TastExpr? expr = null;
            TastBinding[]? recBinds = null;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("bindType".AsSpan())) bt = ReadString();
                    else if (k.SequenceEqual("annotation".AsSpan())) ann = ReadAnn(modName, tt, true);
                    else if (k.SequenceEqual("identifier".AsSpan())) ident = ReadString();
                    else if (k.SequenceEqual("expression".AsSpan())) expr = ReadExpr(modName, tt);
                    else if (k.SequenceEqual("binds".AsSpan()))
                    {
                        ExpectChar('['); SkipWs();
                        if (_src[Pos] == ']') { Pos++; recBinds = Array.Empty<TastBinding>(); }
                        else
                        {
                            var bl = new List<TastBinding>(4);
                            while (true)
                            {
                                SkipWs(); ExpectChar('{'); SkipWs();
                                TastAnn? ia = null; string id = string.Empty; TastExpr? ie = null;
                                if (_src[Pos] != '}')
                                {
                                    while (true)
                                    {
                                        SkipWs(); var ik = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                        if (ik.SequenceEqual("annotation".AsSpan())) ia = ReadAnn(modName, tt, true);
                                        else if (ik.SequenceEqual("identifier".AsSpan())) id = ReadString();
                                        else if (ik.SequenceEqual("expression".AsSpan())) ie = ReadExpr(modName, tt);
                                        else SkipValue();
                                        SkipWs();
                                        if (_src[Pos] == ',') Pos++; else break;
                                    }
                                }
                                ExpectChar('}');
                                bl.Add(new TastBinding(ia!, id, ie!));
                                SkipWs();
                                if (_src[Pos] == ',') Pos++; else break;
                            }
                            ExpectChar(']');
                            recBinds = bl.ToArray();
                        }
                    }
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            return bt == "NonRec" ? new BindNonRec(new TastBinding(ann!, ident, expr!)) : new BindRec(recBinds ?? Array.Empty<TastBinding>());
        }

        public TastExpr ReadExpr(string modName, TastType[] tt)
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            TastAnn? ann = null;
            string et = string.Empty;
            int valPos = -1, argPos = -1;
            TastExpr? fExpr = null, fBody = null, fAbs = null;
            string? fFieldName = null, fTypeName = null, fCtorName = null, fName = null;
            string[]? fFields = null, fFieldNames = null;
            LitProp<TastExpr>[]? fUpdates = null;
            int fTypeArg = 0;
            TastExpr[]? fCaseExprs = null;
            TastCaseAlt[]? fCaseAlts = null;
            TastBind[]? fBinds = null;

            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (k.SequenceEqual("annotation".AsSpan())) ann = ReadAnn(modName, tt, true);
                    else if (k.SequenceEqual("type".AsSpan())) et = ReadString();
                    else if (k.SequenceEqual("value".AsSpan())) { valPos = Pos; SkipValue(); }
                    else if (k.SequenceEqual("argument".AsSpan())) { argPos = Pos; SkipValue(); }
                    else if (k.SequenceEqual("expression".AsSpan())) fExpr = ReadExpr(modName, tt);
                    else if (k.SequenceEqual("fieldName".AsSpan())) fFieldName = ReadStrLit();
                    else if (k.SequenceEqual("updates".AsSpan())) fUpdates = ReadExprObjLit(modName, tt).Props;
                    else if (k.SequenceEqual("typeName".AsSpan())) fTypeName = ReadString();
                    else if (k.SequenceEqual("constructorName".AsSpan())) fCtorName = ReadString();
                    else if (k.SequenceEqual("name".AsSpan())) { if (!TryReadNull()) fName = ReadString(); }
                    else if (k.SequenceEqual("fields".AsSpan())) { if (!TryReadNull()) fFields = ReadStrLitArray(); }
                    else if (k.SequenceEqual("fieldNames".AsSpan())) { if (!TryReadNull()) fFieldNames = ReadStrLitArray(); }
                    else if (k.SequenceEqual("body".AsSpan())) fBody = ReadExpr(modName, tt);
                    else if (k.SequenceEqual("abstraction".AsSpan())) fAbs = ReadExpr(modName, tt);
                    else if (k.SequenceEqual("typeArgument".AsSpan())) fTypeArg = ReadInt();
                    else if (k.SequenceEqual("caseExpressions".AsSpan()))
                    {
                        ExpectChar('['); SkipWs();
                        if (_src[Pos] == ']') { Pos++; fCaseExprs = Array.Empty<TastExpr>(); }
                        else
                        {
                            var cl = new List<TastExpr>(2);
                            while (true) { cl.Add(ReadExpr(modName, tt)); SkipWs(); if (_src[Pos] == ',') Pos++; else break; }
                            ExpectChar(']');
                            fCaseExprs = cl.ToArray();
                        }
                    }
                    else if (k.SequenceEqual("caseAlternatives".AsSpan()))
                    {
                        ExpectChar('['); SkipWs();
                        if (_src[Pos] == ']') { Pos++; fCaseAlts = Array.Empty<TastCaseAlt>(); }
                        else
                        {
                            var al = new List<TastCaseAlt>(4);
                            while (true)
                            {
                                SkipWs(); ExpectChar('{'); SkipWs();
                                TastBinder[]? aBinders = null;
                                bool isGuarded = false;
                                TastExpr? aExpr = null;
                                TastGuard[]? aGuards = null;
                                if (_src[Pos] != '}')
                                {
                                    while (true)
                                    {
                                        SkipWs(); var ak = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                        if (ak.SequenceEqual("binders".AsSpan()))
                                        {
                                            ExpectChar('['); SkipWs();
                                            if (_src[Pos] == ']') { Pos++; aBinders = Array.Empty<TastBinder>(); }
                                            else
                                            {
                                                var bl = new List<TastBinder>(2);
                                                while (true) { bl.Add(ReadBinder(modName, tt)); SkipWs(); if (_src[Pos] == ',') Pos++; else break; }
                                                ExpectChar(']');
                                                aBinders = bl.ToArray();
                                            }
                                        }
                                        else if (ak.SequenceEqual("isGuarded".AsSpan())) isGuarded = ReadBool();
                                        else if (ak.SequenceEqual("expression".AsSpan())) aExpr = ReadExpr(modName, tt);
                                        else if (ak.SequenceEqual("expressions".AsSpan()))
                                        {
                                            ExpectChar('['); SkipWs();
                                            if (_src[Pos] == ']') { Pos++; aGuards = Array.Empty<TastGuard>(); }
                                            else
                                            {
                                                var gl = new List<TastGuard>(2);
                                                while (true)
                                                {
                                                    SkipWs(); ExpectChar('{'); SkipWs();
                                                    TastExpr? gc = null, ge = null;
                                                    if (_src[Pos] != '}')
                                                    {
                                                        while (true)
                                                        {
                                                            SkipWs(); var gk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                                            if (gk.SequenceEqual("guard".AsSpan())) gc = ReadExpr(modName, tt);
                                                            else if (gk.SequenceEqual("expression".AsSpan())) ge = ReadExpr(modName, tt);
                                                            else SkipValue();
                                                            SkipWs();
                                                            if (_src[Pos] == ',') Pos++; else break;
                                                        }
                                                    }
                                                    ExpectChar('}');
                                                    gl.Add(new TastGuard(gc!, ge!));
                                                    SkipWs();
                                                    if (_src[Pos] == ',') Pos++; else break;
                                                }
                                                ExpectChar(']');
                                                aGuards = gl.ToArray();
                                            }
                                        }
                                        else SkipValue();
                                        SkipWs();
                                        if (_src[Pos] == ',') Pos++; else break;
                                    }
                                }
                                ExpectChar('}');
                                al.Add(new TastCaseAlt(aBinders ?? Array.Empty<TastBinder>(), isGuarded ? new GuardGuarded(aGuards ?? Array.Empty<TastGuard>()) : new GuardUnconditional(aExpr!)));
                                SkipWs();
                                if (_src[Pos] == ',') Pos++; else break;
                            }
                            ExpectChar(']');
                            fCaseAlts = al.ToArray();
                        }
                    }
                    else if (k.SequenceEqual("binds".AsSpan()))
                    {
                        ExpectChar('['); SkipWs();
                        if (_src[Pos] == ']') { Pos++; fBinds = Array.Empty<TastBind>(); }
                        else
                        {
                            var bl = new List<TastBind>(4);
                            while (true) { bl.Add(ReadBind(modName, tt)); SkipWs(); if (_src[Pos] == ',') Pos++; else break; }
                            ExpectChar(']');
                            fBinds = bl.ToArray();
                        }
                    }
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            int endPos = Pos;

            TastExpr res;
            switch (et)
            {
                case "Var":
                    Pos = valPos; res = new ExprVar(ann!, ReadQual()); Pos = endPos; return res;
                case "Literal":
                    Pos = valPos; res = new ExprLit(ann!, ReadExprLit(modName, tt)); Pos = endPos; return res;
                case "Constructor":
                    return new ExprConstructor(ann!, fTypeName!, fName ?? fCtorName!, fFields ?? fFieldNames ?? Array.Empty<string>());
                case "Accessor":
                    return new ExprAccessor(ann!, fExpr!, fFieldName!);
                case "ObjectUpdate":
                    return new ExprUpdate(ann!, fExpr!, fUpdates ?? Array.Empty<LitProp<TastExpr>>());
                case "Abs":
                    Pos = argPos; res = new ExprAbs(ann!, ReadString(), fBody!); Pos = endPos; return res;
                case "App":
                    Pos = argPos; res = new ExprApp(ann!, fAbs!, ReadExpr(modName, tt)); Pos = endPos; return res;
                case "TypeApp":
                    return new ExprTypeApp(ann!, fExpr!, tt[fTypeArg]);
                case "Case":
                    return new ExprCase(ann!, fCaseExprs ?? Array.Empty<TastExpr>(), fCaseAlts ?? Array.Empty<TastCaseAlt>());
                case "Let":
                    return new ExprLet(ann!, fBinds ?? Array.Empty<TastBind>(), fExpr!);
                default:
                    throw new InvalidOperationException("Bad expr: " + et);
            }
        }

        public TastModule ReadModuleDirect()
        {
            SkipWs(); ExpectChar('{'); SkipWs();
            int pTypeTable = -1, pModName = -1, pModPath = -1, pSpan = -1;
            int pImports = -1, pExports = -1, pReExports = -1;
            int pDataDecls = -1, pClassDecls = -1, pDecls = -1;
            int pForeign = -1, pForeignAnns = -1, pComments = -1;

            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var k = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    int valStart = Pos;
                    if (k.SequenceEqual("typeTable".AsSpan())) pTypeTable = valStart;
                    else if (k.SequenceEqual("moduleName".AsSpan())) pModName = valStart;
                    else if (k.SequenceEqual("modulePath".AsSpan())) pModPath = valStart;
                    else if (k.SequenceEqual("sourceSpan".AsSpan())) pSpan = valStart;
                    else if (k.SequenceEqual("imports".AsSpan())) pImports = valStart;
                    else if (k.SequenceEqual("exports".AsSpan())) pExports = valStart;
                    else if (k.SequenceEqual("reExports".AsSpan())) pReExports = valStart;
                    else if (k.SequenceEqual("dataDecls".AsSpan())) pDataDecls = valStart;
                    else if (k.SequenceEqual("classDecls".AsSpan())) pClassDecls = valStart;
                    else if (k.SequenceEqual("decls".AsSpan())) pDecls = valStart;
                    else if (k.SequenceEqual("foreign".AsSpan())) pForeign = valStart;
                    else if (k.SequenceEqual("foreignAnnotations".AsSpan())) pForeignAnns = valStart;
                    else if (k.SequenceEqual("comments".AsSpan())) pComments = valStart;
                    SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');

            TastType[] tt = Array.Empty<TastType>();
            if (pTypeTable >= 0)
            {
                Pos = pTypeTable;
                if (!TryReadNull())
                {
                    ExpectChar('['); SkipWs();
                    if (_src[Pos] != ']')
                    {
                        var refs = new List<TypeRef>(256);
                        while (true) { refs.Add(ReadTypeRef()); SkipWs(); if (_src[Pos] == ',') Pos++; else break; }
                        ExpectChar(']');
                        tt = ResolveTypeTable(refs.ToArray());
                    }
                }
            }

            Pos = pModName;
            string name = ReadModuleName();
            Pos = pModPath;
            string path = ReadString();

            Pos = pSpan;
            ExpectChar('{'); SkipWs();
            int sLine = 0, sCol = 0, eLine = 0, eCol = 0;
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); var sk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    if (sk.SequenceEqual("start".AsSpan())) { ExpectChar('['); SkipWs(); sLine = ReadInt(); SkipWs(); ExpectChar(','); SkipWs(); sCol = ReadInt(); SkipWs(); ExpectChar(']'); }
                    else if (sk.SequenceEqual("end".AsSpan())) { ExpectChar('['); SkipWs(); eLine = ReadInt(); SkipWs(); ExpectChar(','); SkipWs(); eCol = ReadInt(); SkipWs(); ExpectChar(']'); }
                    else SkipValue();
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            var span = new TastSpan(path, new TastPos(sLine, sCol), new TastPos(eLine, eCol));

            Pos = pImports;
            ExpectChar('['); SkipWs();
            TastImport[] imports;
            if (_src[Pos] == ']') { Pos++; imports = Array.Empty<TastImport>(); }
            else
            {
                var il = new List<TastImport>(16);
                while (true)
                {
                    SkipWs(); ExpectChar('{'); SkipWs();
                    TastAnn? ia = null; string im = string.Empty;
                    if (_src[Pos] != '}')
                    {
                        while (true)
                        {
                            SkipWs(); var ik = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                            if (ik.SequenceEqual("annotation".AsSpan())) ia = ReadAnn(name, tt, true);
                            else if (ik.SequenceEqual("moduleName".AsSpan())) im = ReadModuleName();
                            else SkipValue();
                            SkipWs();
                            if (_src[Pos] == ',') Pos++; else break;
                        }
                    }
                    ExpectChar('}');
                    il.Add(new TastImport(ia!, im));
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
                ExpectChar(']');
                imports = il.ToArray();
            }

            Pos = pExports;
            string[] exports = ReadStrArray();

            Pos = pReExports;
            ExpectChar('{'); SkipWs();
            var reMap = new List<(string Mod, string[] Ids)>();
            if (_src[Pos] != '}')
            {
                while (true)
                {
                    SkipWs(); string mn = ReadString(); SkipWs(); ExpectChar(':'); SkipWs();
                    reMap.Add((mn, ReadStrArray()));
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
            }
            ExpectChar('}');
            reMap.Sort((a, b) => string.CompareOrdinal(a.Mod, b.Mod));
            var reList = new List<TastReExport>();
            for (int i = 0; i < reMap.Count; i++)
            {
                var ids = reMap[i].Ids;
                for (int j = 0; j < ids.Length; j++) reList.Add(new TastReExport(reMap[i].Mod, ids[j]));
            }

            TastDataDecl[] dataDecls = Array.Empty<TastDataDecl>();
            if (pDataDecls >= 0)
            {
                Pos = pDataDecls;
                if (!TryReadNull())
                {
                    ExpectChar('['); SkipWs();
                    if (_src[Pos] != ']')
                    {
                        var dl = new List<TastDataDecl>(8);
                        while (true)
                        {
                            SkipWs(); ExpectChar('{'); SkipWs();
                            string? dn = null, dtn = null; string[]? dv = null, dtv = null; TastDataCtor[]? ctors = null;
                            if (_src[Pos] != '}')
                            {
                                while (true)
                                {
                                    SkipWs(); var dk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                    if (dk.SequenceEqual("name".AsSpan())) { if (!TryReadNull()) dn = ReadString(); }
                                    else if (dk.SequenceEqual("typeName".AsSpan())) dtn = ReadString();
                                    else if (dk.SequenceEqual("vars".AsSpan())) { if (!TryReadNull()) dv = ReadStrArray(); }
                                    else if (dk.SequenceEqual("typeVars".AsSpan())) { if (!TryReadNull()) dtv = ReadStrArray(); }
                                    else if (dk.SequenceEqual("constructors".AsSpan()))
                                    {
                                        ExpectChar('['); SkipWs();
                                        if (_src[Pos] == ']') { Pos++; ctors = Array.Empty<TastDataCtor>(); }
                                        else
                                        {
                                            var cl = new List<TastDataCtor>(4);
                                            while (true)
                                            {
                                                SkipWs(); ExpectChar('{'); SkipWs();
                                                string? cn = null, ctn = null; int[]? cf = null, cft = null;
                                                if (_src[Pos] != '}')
                                                {
                                                    while (true)
                                                    {
                                                        SkipWs(); var ck = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                                        if (ck.SequenceEqual("name".AsSpan())) { if (!TryReadNull()) cn = ReadString(); }
                                                        else if (ck.SequenceEqual("constructorName".AsSpan())) ctn = ReadString();
                                                        else if (ck.SequenceEqual("fields".AsSpan())) { if (!TryReadNull()) cf = ReadIntArray(); }
                                                        else if (ck.SequenceEqual("fieldTypes".AsSpan())) { if (!TryReadNull()) cft = ReadIntArray(); }
                                                        else SkipValue();
                                                        SkipWs();
                                                        if (_src[Pos] == ',') Pos++; else break;
                                                    }
                                                }
                                                ExpectChar('}');
                                                int[] chosen = cf ?? cft ?? Array.Empty<int>();
                                                var ftys = chosen.Length == 0 ? Array.Empty<TastType>() : new TastType[chosen.Length];
                                                for (int k2 = 0; k2 < chosen.Length; k2++) ftys[k2] = tt[chosen[k2]];
                                                cl.Add(new TastDataCtor(cn ?? ctn!, ftys));
                                                SkipWs();
                                                if (_src[Pos] == ',') Pos++; else break;
                                            }
                                            ExpectChar(']');
                                            ctors = cl.ToArray();
                                        }
                                    }
                                    else SkipValue();
                                    SkipWs();
                                    if (_src[Pos] == ',') Pos++; else break;
                                }
                            }
                            ExpectChar('}');
                            dl.Add(new TastDataDecl(dn ?? dtn!, dv ?? dtv ?? Array.Empty<string>(), ctors ?? Array.Empty<TastDataCtor>()));
                            SkipWs();
                            if (_src[Pos] == ',') Pos++; else break;
                        }
                        ExpectChar(']');
                        dataDecls = dl.ToArray();
                    }
                }
            }

            TastClassDecl[] classDecls = Array.Empty<TastClassDecl>();
            if (pClassDecls >= 0)
            {
                Pos = pClassDecls;
                if (!TryReadNull())
                {
                    ExpectChar('['); SkipWs();
                    if (_src[Pos] != ']')
                    {
                        var cl = new List<TastClassDecl>(4);
                        while (true)
                        {
                            SkipWs(); ExpectChar('{'); SkipWs();
                            string cn = string.Empty; string[]? cv = null; TConstraint[]? scs = null; TastMethod[]? ms = null;
                            if (_src[Pos] != '}')
                            {
                                while (true)
                                {
                                    SkipWs(); var ck = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                    if (ck.SequenceEqual("name".AsSpan())) cn = ReadString();
                                    else if (ck.SequenceEqual("vars".AsSpan())) { if (!TryReadNull()) cv = ReadStrArray(); }
                                    else if (ck.SequenceEqual("superclasses".AsSpan()))
                                    {
                                        ExpectChar('['); SkipWs();
                                        if (_src[Pos] == ']') { Pos++; scs = Array.Empty<TConstraint>(); }
                                        else
                                        {
                                            var sl = new List<TConstraint>(2);
                                            while (true)
                                            {
                                                SkipWs(); ExpectChar('{'); SkipWs();
                                                string[] sfqn = Array.Empty<string>(); int[] sargs = Array.Empty<int>();
                                                if (_src[Pos] != '}')
                                                {
                                                    while (true)
                                                    {
                                                        SkipWs(); var sk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                                        if (sk.SequenceEqual("fqn".AsSpan())) sfqn = ReadStrArray();
                                                        else if (sk.SequenceEqual("args".AsSpan())) sargs = ReadIntArray();
                                                        else SkipValue();
                                                        SkipWs();
                                                        if (_src[Pos] == ',') Pos++; else break;
                                                    }
                                                }
                                                ExpectChar('}');
                                                var atys = sargs.Length == 0 ? Array.Empty<TastType>() : new TastType[sargs.Length];
                                                for (int k2 = 0; k2 < sargs.Length; k2++) atys[k2] = tt[sargs[k2]];
                                                sl.Add(new TConstraint(sfqn, atys));
                                                SkipWs();
                                                if (_src[Pos] == ',') Pos++; else break;
                                            }
                                            ExpectChar(']');
                                            scs = sl.ToArray();
                                        }
                                    }
                                    else if (ck.SequenceEqual("methods".AsSpan()))
                                    {
                                        ExpectChar('['); SkipWs();
                                        if (_src[Pos] == ']') { Pos++; ms = Array.Empty<TastMethod>(); }
                                        else
                                        {
                                            var ml = new List<TastMethod>(4);
                                            while (true)
                                            {
                                                SkipWs(); ExpectChar('{'); SkipWs();
                                                string mn = string.Empty; int mt = 0;
                                                if (_src[Pos] != '}')
                                                {
                                                    while (true)
                                                    {
                                                        SkipWs(); var mk = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                                                        if (mk.SequenceEqual("name".AsSpan())) mn = ReadString();
                                                        else if (mk.SequenceEqual("type".AsSpan())) mt = ReadInt();
                                                        else SkipValue();
                                                        SkipWs();
                                                        if (_src[Pos] == ',') Pos++; else break;
                                                    }
                                                }
                                                ExpectChar('}');
                                                ml.Add(new TastMethod(mn, tt[mt]));
                                                SkipWs();
                                                if (_src[Pos] == ',') Pos++; else break;
                                            }
                                            ExpectChar(']');
                                            ms = ml.ToArray();
                                        }
                                    }
                                    else SkipValue();
                                    SkipWs();
                                    if (_src[Pos] == ',') Pos++; else break;
                                }
                            }
                            ExpectChar('}');
                            cl.Add(new TastClassDecl(cn, cv ?? Array.Empty<string>(), scs ?? Array.Empty<TConstraint>(), ms ?? Array.Empty<TastMethod>()));
                            SkipWs();
                            if (_src[Pos] == ',') Pos++; else break;
                        }
                        ExpectChar(']');
                        classDecls = cl.ToArray();
                    }
                }
            }

            Pos = pDecls;
            ExpectChar('['); SkipWs();
            TastBind[] decls;
            if (_src[Pos] == ']') { Pos++; decls = Array.Empty<TastBind>(); }
            else
            {
                var dl = new List<TastBind>(32);
                while (true) { dl.Add(ReadBind(name, tt)); SkipWs(); if (_src[Pos] == ',') Pos++; else break; }
                ExpectChar(']');
                decls = dl.ToArray();
            }

            Dictionary<string, TastType?>? fAnnMap = null;
            if (pForeignAnns >= 0)
            {
                Pos = pForeignAnns;
                if (!TryReadNull())
                {
                    ExpectChar('{'); SkipWs();
                    if (_src[Pos] != '}')
                    {
                        fAnnMap = new Dictionary<string, TastType?>(StringComparer.Ordinal);
                        while (true)
                        {
                            SkipWs(); string fk = ReadString(); SkipWs(); ExpectChar(':'); SkipWs();
                            fAnnMap[fk] = ReadAnn(name, tt, false).Type;
                            SkipWs();
                            if (_src[Pos] == ',') Pos++; else break;
                        }
                    }
                    ExpectChar('}');
                }
            }

            Pos = pForeign;
            string[] foreignIds = ReadStrArray();
            var foreignArr = foreignIds.Length == 0 ? Array.Empty<TastForeign>() : new TastForeign[foreignIds.Length];
            for (int i = 0; i < foreignIds.Length; i++)
            {
                string fid = foreignIds[i];
                TastType? fty = (fAnnMap is not null && fAnnMap.TryGetValue(fid, out var t)) ? t : null;
                foreignArr[i] = new TastForeign(fid, fty);
            }
            Array.Sort(foreignArr, static (a, b) => string.CompareOrdinal(a.Id, b.Id));

            Pos = pComments;
            ExpectChar('['); SkipWs();
            TastComment[] comments;
            if (_src[Pos] == ']') { Pos++; comments = Array.Empty<TastComment>(); }
            else
            {
                var cl = new List<TastComment>(4);
                while (true)
                {
                    SkipWs(); ExpectChar('{'); SkipWs();
                    var ck = ReadKeySpan(out _); SkipWs(); ExpectChar(':'); SkipWs();
                    string cv = ReadString();
                    SkipWs(); ExpectChar('}');
                    cl.Add(new TastComment(ck.SequenceEqual("LineComment".AsSpan()) ? "LineComment" : "BlockComment", cv));
                    SkipWs();
                    if (_src[Pos] == ',') Pos++; else break;
                }
                ExpectChar(']');
                comments = cl.ToArray();
            }

            return new TastModule(name, path, span, imports, exports, reList.ToArray(), dataDecls, classDecls, decls, foreignArr, comments);
        }
    }

    private static ImpNode ParseImp(string text)
    {
        var r = new ImpReader(text);
        ImpNode n = r.ReadNode();
        r.SkipWs();
        if (r.Pos != text.Length) throw new FormatException("Trailing JSON");
        return n;
    }

    private static string CanonicalHashImpNode(ImpNode node)
    {
        var sb = new StringBuilder(512);
        WriteCanonicalImpNode(node, sb);
        return Sha256Hex(sb.ToString());
    }

    private static void WriteCanonicalImpNode(ImpNode node, StringBuilder sb)
    {
        switch (node.Kind)
        {
            case ImpKind.Null: sb.Append("null"); break;
            case ImpKind.Bool: sb.Append(node.BoolVal ? "true" : "false"); break;
            case ImpKind.Number: WriteJsNumber(node.NumVal, sb); break;
            case ImpKind.String: WriteJsonString(node.StrVal!, sb); break;
            case ImpKind.Array:
                sb.Append('[');
                var arr = node.ArrVal!;
                for (int i = 0; i < arr.Length; i++) { if (i > 0) sb.Append(','); WriteCanonicalImpNode(arr[i], sb); }
                sb.Append(']');
                break;
            case ImpKind.Object:
            {
                var props = node.ObjVal!;
                var dedup = new Dictionary<string, ImpNode>(props.Length, StringComparer.Ordinal);
                for (int i = 0; i < props.Length; i++) dedup[props[i].Key] = props[i].Value;
                var keys = new List<string>(dedup.Keys);
                keys.Sort(StringComparer.Ordinal);
                sb.Append('{');
                for (int i = 0; i < keys.Count; i++) { if (i > 0) sb.Append(','); WriteJsonString(keys[i], sb); sb.Append(':'); WriteCanonicalImpNode(dedup[keys[i]], sb); }
                sb.Append('}');
                break;
            }
        }
    }

    private static int DecodeIntImp(ImpNode n)
    {
        double d = n.NumVal;
        if (d == 2147483648.0) return int.MinValue;
        if (Math.Floor(d) != d || d < -2147483648.0 || d > 2147483647.0) throw new InvalidOperationException("Int");
        return (int)d;
    }

    private static string DecodeStrLitImp(ImpNode n)
    {
        if (n.Kind == ImpKind.String) return n.StrVal!;
        var arr = n.ArrVal!;
        var sb = new StringBuilder(arr.Length);
        for (int i = 0; i < arr.Length; i++)
        {
            int cp = (int)arr[i].NumVal;
            if (cp > 0xFFFF) sb.Append(char.ConvertFromUtf32(cp));
            else sb.Append((char)cp);
        }
        return sb.ToString();
    }

    private static string[] ReadStrArrayImp(ImpNode n)
    {
        var arr = n.ArrVal!;
        if (arr.Length == 0) return Array.Empty<string>();
        var res = new string[arr.Length];
        for (int i = 0; i < arr.Length; i++) res[i] = arr[i].StrVal!;
        return res;
    }

    private static string[] ReadStrLitArrayImp(ImpNode n)
    {
        var arr = n.ArrVal!;
        if (arr.Length == 0) return Array.Empty<string>();
        var res = new string[arr.Length];
        for (int i = 0; i < arr.Length; i++) res[i] = DecodeStrLitImp(arr[i]);
        return res;
    }

    private static int[] ReadIntArrayImp(ImpNode n)
    {
        var arr = n.ArrVal!;
        if (arr.Length == 0) return Array.Empty<int>();
        var res = new int[arr.Length];
        for (int i = 0; i < arr.Length; i++) res[i] = DecodeIntImp(arr[i]);
        return res;
    }

    private static string JoinModNameImp(ImpNode n)
    {
        var arr = n.ArrVal!;
        if (arr.Length == 1) return arr[0].StrVal!;
        var sb = new StringBuilder(32);
        for (int i = 0; i < arr.Length; i++) { if (i > 0) sb.Append('.'); sb.Append(arr[i].StrVal!); }
        return sb.ToString();
    }

    private static TypeRef ParseTypeRefImp(ImpNode n)
    {
        if (n.Kind == ImpKind.String) return new RefStatic(PrimByName(n.StrVal!));
        var ps = n.ObjVal!;
        string? tk = null;
        int iTv = -1, iName = -1, iVal = -1, iFqn = -1, iArgs = -1, iCtor = -1, iRet = -1, iEl = -1, iRow = -1, iFields = -1, iTail = -1, iVars = -1, iBody = -1, iCs = -1;
        for (int i = 0; i < ps.Length; i++)
        {
            string k = ps[i].Key;
            if (k == "type") tk = ps[i].Value.StrVal;
            else if (k == "TypeVar") iTv = i;
            else if (k == "name") iName = i;
            else if (k == "value") iVal = i;
            else if (k == "fqn") iFqn = i;
            else if (k == "args") iArgs = i;
            else if (k == "constructor") iCtor = i;
            else if (k == "ret") iRet = i;
            else if (k == "element") iEl = i;
            else if (k == "row") iRow = i;
            else if (k == "fields") iFields = i;
            else if (k == "tail") iTail = i;
            else if (k == "vars") iVars = i;
            else if (k == "body") iBody = i;
            else if (k == "constraints") iCs = i;
        }
        if (tk is null) return iTv >= 0 ? new RefStatic(new TTypeVar(DecodeStrLitImp(ps[iTv].Value))) : throw new InvalidOperationException("Bad typeRef");
        switch (tk)
        {
            case "Int": return new RefStatic(TPrim.TInt);
            case "Number": return new RefStatic(TPrim.TNumber);
            case "String": return new RefStatic(TPrim.TString);
            case "Char": return new RefStatic(TPrim.TChar);
            case "Boolean": return new RefStatic(TPrim.TBoolean);
            case "Unit": return new RefStatic(TPrim.TUnit);
            case "Any": return new RefStatic(TPrim.TAny);
            case "TypeVar": return new RefStatic(new TTypeVar(DecodeStrLitImp(ps[iName].Value)));
            case "TypeLevelString": return new RefStatic(new TTypeLevelString(DecodeStrLitImp(ps[iVal].Value)));
            case "Adt": { var fqn = ReadStrArrayImp(ps[iFqn].Value); return new RefAdt(string.Join('.', fqn), fqn, ReadIntArrayImp(ps[iArgs].Value)); }
            case "TypeApp": return new RefTypeApp(DecodeIntImp(ps[iCtor].Value), ReadIntArrayImp(ps[iArgs].Value));
            case "Func": return new RefFunc(ReadIntArrayImp(ps[iArgs].Value), DecodeIntImp(ps[iRet].Value));
            case "Array": return new RefArray(DecodeIntImp(ps[iEl].Value));
            case "Record": return new RefRecord(DecodeIntImp(ps[iRow].Value));
            case "Row":
            {
                var fa = ps[iFields].Value.ArrVal!;
                var fs = fa.Length == 0 ? Array.Empty<RefRowField>() : new RefRowField[fa.Length];
                for (int i = 0; i < fa.Length; i++)
                {
                    var fp = fa[i].ObjVal!;
                    string lbl = string.Empty; int tid = 0;
                    for (int j = 0; j < fp.Length; j++) { if (fp[j].Key == "label") lbl = DecodeStrLitImp(fp[j].Value); else if (fp[j].Key == "type") tid = DecodeIntImp(fp[j].Value); }
                    fs[i] = new RefRowField(lbl, tid);
                }
                int? tail = (iTail >= 0 && ps[iTail].Value.Kind != ImpKind.Null) ? DecodeIntImp(ps[iTail].Value) : null;
                return new RefRow(fs, tail);
            }
            case "ForAll": return new RefForAll(ReadStrArrayImp(ps[iVars].Value), DecodeIntImp(ps[iBody].Value));
            case "TypeLam": return new RefTypeLam(ReadStrArrayImp(ps[iVars].Value), DecodeIntImp(ps[iBody].Value));
            case "ConstrainedType":
            {
                var ca = ps[iCs].Value.ArrVal!;
                var cs = ca.Length == 0 ? Array.Empty<RefConstraint>() : new RefConstraint[ca.Length];
                for (int i = 0; i < ca.Length; i++)
                {
                    var cp = ca[i].ObjVal!;
                    string[] cfqn = Array.Empty<string>(); int[] cargs = Array.Empty<int>();
                    for (int j = 0; j < cp.Length; j++) { if (cp[j].Key == "fqn") cfqn = ReadStrArrayImp(cp[j].Value); else if (cp[j].Key == "args") cargs = ReadIntArrayImp(cp[j].Value); }
                    cs[i] = new RefConstraint(cfqn, cargs);
                }
                return new RefConstrained(cs, DecodeIntImp(ps[iBody].Value));
            }
            default: throw new InvalidOperationException("Bad typeRef: " + tk);
        }
    }

    private static TastAnn DecodeAnnImp(string modName, TastType[] tt, ImpNode n, bool withUsage)
    {
        var ps = n.ObjVal!;
        TastMeta? meta = null; TastType? ty = null; BindingUsage? bu = null; VariableUse? vu = null;
        for (int i = 0; i < ps.Length; i++)
        {
            string k = ps[i].Key;
            var v = ps[i].Value;
            if (k == "meta" && v.Kind != ImpKind.Null)
            {
                var mp = v.ObjVal!;
                string mt = string.Empty, ct = string.Empty; string[]? ids = null;
                for (int j = 0; j < mp.Length; j++)
                {
                    if (mp[j].Key == "metaType") mt = mp[j].Value.StrVal!;
                    else if (mp[j].Key == "constructorType") ct = mp[j].Value.StrVal!;
                    else if (mp[j].Key == "identifiers") ids = ReadStrArrayImp(mp[j].Value);
                }
                meta = mt == "IsConstructor" ? new MetaIsConstructor(ct, ids ?? Array.Empty<string>()) : new MetaSimple(mt);
            }
            else if (k == "type" && v.Kind != ImpKind.Null)
            {
                int tid = DecodeIntImp(v);
                if (tid >= 0 && tid < tt.Length) ty = tt[tid];
            }
            else if (withUsage && k == "bindingUsage" && v.Kind != ImpKind.Null)
            {
                var bp = v.ObjVal!;
                int bid = 0; int? mu = null; bool? esc = null;
                for (int j = 0; j < bp.Length; j++)
                {
                    if (bp[j].Key == "bindingId") bid = DecodeIntImp(bp[j].Value);
                    else if (bp[j].Key == "maxUses" && bp[j].Value.Kind != ImpKind.Null)
                    {
                        double mv = bp[j].Value.NumVal;
                        if (Math.Floor(mv) != mv || mv < 0) throw new InvalidOperationException("maxUses");
                        mu = mv <= 2147483647.0 ? (int)mv : null;
                    }
                    else if (bp[j].Key == "hasEscapingUseContext" && bp[j].Value.Kind != ImpKind.Null) esc = bp[j].Value.BoolVal;
                }
                bu = new BindingUsage(new BindingId(modName, bid), mu, esc);
            }
            else if (withUsage && k == "variableUse" && v.Kind != ImpKind.Null)
            {
                var vp = v.ObjVal!;
                int bid = 0; bool? llu = null;
                for (int j = 0; j < vp.Length; j++)
                {
                    if (vp[j].Key == "bindingId") bid = DecodeIntImp(vp[j].Value);
                    else if (vp[j].Key == "lastLocalUse" && vp[j].Value.Kind != ImpKind.Null)
                    {
                        if (!vp[j].Value.BoolVal) throw new InvalidOperationException("lastLocalUse");
                        llu = true;
                    }
                }
                vu = new VariableUse(new BindingId(modName, bid), llu);
            }
        }
        return new TastAnn(EmptySpan, meta, ty, (bu is null && vu is null) ? null : new SourceUsage(bu, vu));
    }

    private static TastQual DecodeQualImp(ImpNode n)
    {
        var ps = n.ObjVal!;
        string? mod = null; string id = string.Empty;
        for (int i = 0; i < ps.Length; i++)
        {
            if (ps[i].Key == "moduleName" && ps[i].Value.Kind != ImpKind.Null) mod = JoinModNameImp(ps[i].Value);
            else if (ps[i].Key == "identifier") id = ps[i].Value.StrVal!;
        }
        return new TastQual(mod, id);
    }

    private static TastLit<TastBinder> DecodeBinderLitImp(string modName, TastType[] tt, ImpNode n)
    {
        var ps = n.ObjVal!;
        string lt = string.Empty; int iv = -1;
        for (int i = 0; i < ps.Length; i++) { if (ps[i].Key == "literalType") lt = ps[i].Value.StrVal!; else if (ps[i].Key == "value") iv = i; }
        var val = ps[iv].Value;
        switch (lt)
        {
            case "IntLiteral": return new LitInt<TastBinder>(DecodeIntImp(val));
            case "NumberLiteral": return new LitNumber<TastBinder>(val.NumVal);
            case "StringLiteral": return new LitString<TastBinder>(DecodeStrLitImp(val));
            case "CharLiteral": return new LitChar<TastBinder>(val.StrVal!);
            case "BooleanLiteral": return new LitBoolean<TastBinder>(val.BoolVal);
            case "ArrayLiteral":
            {
                var a = val.ArrVal!;
                var r = a.Length == 0 ? Array.Empty<TastBinder>() : new TastBinder[a.Length];
                for (int i = 0; i < a.Length; i++) r[i] = DecodeBinderImp(modName, tt, a[i]);
                return new LitArray<TastBinder>(r);
            }
            case "ObjectLiteral":
            {
                var a = val.ArrVal!;
                var r = a.Length == 0 ? Array.Empty<LitProp<TastBinder>>() : new LitProp<TastBinder>[a.Length];
                for (int i = 0; i < a.Length; i++) { var kv = a[i].ArrVal!; r[i] = new LitProp<TastBinder>(DecodeStrLitImp(kv[0]), DecodeBinderImp(modName, tt, kv[1])); }
                return new LitRecord<TastBinder>(r);
            }
            default: throw new InvalidOperationException("Bad literal: " + lt);
        }
    }

    private static TastLit<TastExpr> DecodeExprLitImp(string modName, TastType[] tt, ImpNode n)
    {
        var ps = n.ObjVal!;
        string lt = string.Empty; int iv = -1;
        for (int i = 0; i < ps.Length; i++) { if (ps[i].Key == "literalType") lt = ps[i].Value.StrVal!; else if (ps[i].Key == "value") iv = i; }
        var val = ps[iv].Value;
        switch (lt)
        {
            case "IntLiteral": return new LitInt<TastExpr>(DecodeIntImp(val));
            case "NumberLiteral": return new LitNumber<TastExpr>(val.NumVal);
            case "StringLiteral": return new LitString<TastExpr>(DecodeStrLitImp(val));
            case "CharLiteral": return new LitChar<TastExpr>(val.StrVal!);
            case "BooleanLiteral": return new LitBoolean<TastExpr>(val.BoolVal);
            case "ArrayLiteral":
            {
                var a = val.ArrVal!;
                var r = a.Length == 0 ? Array.Empty<TastExpr>() : new TastExpr[a.Length];
                for (int i = 0; i < a.Length; i++) r[i] = DecodeExprImp(modName, tt, a[i]);
                return new LitArray<TastExpr>(r);
            }
            case "ObjectLiteral":
            {
                var a = val.ArrVal!;
                var r = a.Length == 0 ? Array.Empty<LitProp<TastExpr>>() : new LitProp<TastExpr>[a.Length];
                for (int i = 0; i < a.Length; i++) { var kv = a[i].ArrVal!; r[i] = new LitProp<TastExpr>(DecodeStrLitImp(kv[0]), DecodeExprImp(modName, tt, kv[1])); }
                return new LitRecord<TastExpr>(r);
            }
            default: throw new InvalidOperationException("Bad literal: " + lt);
        }
    }

    private static TastBinder DecodeBinderImp(string modName, TastType[] tt, ImpNode n)
    {
        var ps = n.ObjVal!;
        TastAnn? ann = null; string bt = string.Empty, ident = string.Empty;
        int iLit = -1, iTy = -1, iCt = -1, iNm = -1, iBs = -1, iIn = -1;
        for (int i = 0; i < ps.Length; i++)
        {
            string k = ps[i].Key;
            if (k == "annotation") ann = DecodeAnnImp(modName, tt, ps[i].Value, true);
            else if (k == "binderType") bt = ps[i].Value.StrVal!;
            else if (k == "identifier") ident = ps[i].Value.StrVal!;
            else if (k == "literal") iLit = i;
            else if (k == "typeName") iTy = i;
            else if (k == "constructorName") iCt = i;
            else if (k == "name" && ps[i].Value.Kind != ImpKind.Null) iNm = i;
            else if (k == "binders") iBs = i;
            else if (k == "binder") iIn = i;
        }
        switch (bt)
        {
            case "NullBinder": return new BinderNull(ann!);
            case "VarBinder": return new BinderVar(ann!, ident);
            case "LiteralBinder": return new BinderLit(ann!, DecodeBinderLitImp(modName, tt, ps[iLit].Value));
            case "ConstructorBinder":
            {
                var ba = ps[iBs].Value.ArrVal!;
                var bs = ba.Length == 0 ? Array.Empty<TastBinder>() : new TastBinder[ba.Length];
                for (int i = 0; i < ba.Length; i++) bs[i] = DecodeBinderImp(modName, tt, ba[i]);
                return new BinderConstructor(ann!, DecodeQualImp(ps[iTy].Value), DecodeQualImp(ps[iNm >= 0 ? iNm : iCt].Value), bs);
            }
            case "NamedBinder": return new BinderNamed(ann!, ident, DecodeBinderImp(modName, tt, ps[iIn].Value));
            default: throw new InvalidOperationException("Bad binder: " + bt);
        }
    }

    private static TastExpr DecodeExprImp(string modName, TastType[] tt, ImpNode n)
    {
        var ps = n.ObjVal!;
        TastAnn? ann = null; string et = string.Empty;
        int iVal = -1, iExpr = -1, iFn = -1, iUpd = -1, iTyN = -1, iCtN = -1, iNm = -1, iFs = -1, iFNs = -1, iArg = -1, iBody = -1, iAbs = -1, iTa = -1, iCE = -1, iCA = -1, iBs = -1;
        for (int i = 0; i < ps.Length; i++)
        {
            string k = ps[i].Key;
            if (k == "annotation") ann = DecodeAnnImp(modName, tt, ps[i].Value, true);
            else if (k == "type") et = ps[i].Value.StrVal!;
            else if (k == "value") iVal = i;
            else if (k == "expression") iExpr = i;
            else if (k == "fieldName") iFn = i;
            else if (k == "updates") iUpd = i;
            else if (k == "typeName") iTyN = i;
            else if (k == "constructorName") iCtN = i;
            else if (k == "name" && ps[i].Value.Kind != ImpKind.Null) iNm = i;
            else if (k == "fields" && ps[i].Value.Kind != ImpKind.Null) iFs = i;
            else if (k == "fieldNames" && ps[i].Value.Kind != ImpKind.Null) iFNs = i;
            else if (k == "argument") iArg = i;
            else if (k == "body") iBody = i;
            else if (k == "abstraction") iAbs = i;
            else if (k == "typeArgument") iTa = i;
            else if (k == "caseExpressions") iCE = i;
            else if (k == "caseAlternatives") iCA = i;
            else if (k == "binds") iBs = i;
        }
        switch (et)
        {
            case "Var": return new ExprVar(ann!, DecodeQualImp(ps[iVal].Value));
            case "Literal": return new ExprLit(ann!, DecodeExprLitImp(modName, tt, ps[iVal].Value));
            case "Constructor": return new ExprConstructor(ann!, ps[iTyN].Value.StrVal!, ps[iNm >= 0 ? iNm : iCtN].Value.StrVal!, ReadStrLitArrayImp(ps[iFs >= 0 ? iFs : iFNs].Value));
            case "Accessor": return new ExprAccessor(ann!, DecodeExprImp(modName, tt, ps[iExpr].Value), DecodeStrLitImp(ps[iFn].Value));
            case "ObjectUpdate":
            {
                var ua = ps[iUpd].Value.ArrVal!;
                var us = ua.Length == 0 ? Array.Empty<LitProp<TastExpr>>() : new LitProp<TastExpr>[ua.Length];
                for (int i = 0; i < ua.Length; i++) { var kv = ua[i].ArrVal!; us[i] = new LitProp<TastExpr>(DecodeStrLitImp(kv[0]), DecodeExprImp(modName, tt, kv[1])); }
                return new ExprUpdate(ann!, DecodeExprImp(modName, tt, ps[iExpr].Value), us);
            }
            case "Abs": return new ExprAbs(ann!, ps[iArg].Value.StrVal!, DecodeExprImp(modName, tt, ps[iBody].Value));
            case "App": return new ExprApp(ann!, DecodeExprImp(modName, tt, ps[iAbs].Value), DecodeExprImp(modName, tt, ps[iArg].Value));
            case "TypeApp": return new ExprTypeApp(ann!, DecodeExprImp(modName, tt, ps[iExpr].Value), tt[DecodeIntImp(ps[iTa].Value)]);
            case "Case":
            {
                var cea = ps[iCE].Value.ArrVal!;
                var es = cea.Length == 0 ? Array.Empty<TastExpr>() : new TastExpr[cea.Length];
                for (int i = 0; i < cea.Length; i++) es[i] = DecodeExprImp(modName, tt, cea[i]);
                var caa = ps[iCA].Value.ArrVal!;
                var alts = caa.Length == 0 ? Array.Empty<TastCaseAlt>() : new TastCaseAlt[caa.Length];
                for (int i = 0; i < caa.Length; i++)
                {
                    var ap = caa[i].ObjVal!;
                    int iAB = -1, iAE = -1, iAEs = -1; bool isG = false;
                    for (int j = 0; j < ap.Length; j++)
                    {
                        if (ap[j].Key == "binders") iAB = j;
                        else if (ap[j].Key == "isGuarded") isG = ap[j].Value.BoolVal;
                        else if (ap[j].Key == "expression") iAE = j;
                        else if (ap[j].Key == "expressions") iAEs = j;
                    }
                    var ba = ap[iAB].Value.ArrVal!;
                    var bs = ba.Length == 0 ? Array.Empty<TastBinder>() : new TastBinder[ba.Length];
                    for (int j = 0; j < ba.Length; j++) bs[j] = DecodeBinderImp(modName, tt, ba[j]);
                    TastCaseGuard guard;
                    if (isG)
                    {
                        var ga = ap[iAEs].Value.ArrVal!;
                        var gs = ga.Length == 0 ? Array.Empty<TastGuard>() : new TastGuard[ga.Length];
                        for (int j = 0; j < ga.Length; j++)
                        {
                            var gp = ga[j].ObjVal!;
                            int igc = -1, ige = -1;
                            for (int m = 0; m < gp.Length; m++) { if (gp[m].Key == "guard") igc = m; else if (gp[m].Key == "expression") ige = m; }
                            gs[j] = new TastGuard(DecodeExprImp(modName, tt, gp[igc].Value), DecodeExprImp(modName, tt, gp[ige].Value));
                        }
                        guard = new GuardGuarded(gs);
                    }
                    else guard = new GuardUnconditional(DecodeExprImp(modName, tt, ap[iAE].Value));
                    alts[i] = new TastCaseAlt(bs, guard);
                }
                return new ExprCase(ann!, es, alts);
            }
            case "Let":
            {
                var ba = ps[iBs].Value.ArrVal!;
                var bs = ba.Length == 0 ? Array.Empty<TastBind>() : new TastBind[ba.Length];
                for (int i = 0; i < ba.Length; i++) bs[i] = DecodeBindImp(modName, tt, ba[i]);
                return new ExprLet(ann!, bs, DecodeExprImp(modName, tt, ps[iExpr].Value));
            }
            default: throw new InvalidOperationException("Bad expr: " + et);
        }
    }

    private static TastBind DecodeBindImp(string modName, TastType[] tt, ImpNode n)
    {
        var ps = n.ObjVal!;
        string bt = string.Empty; int iAnn = -1, iId = -1, iEx = -1, iBs = -1;
        for (int i = 0; i < ps.Length; i++)
        {
            string k = ps[i].Key;
            if (k == "bindType") bt = ps[i].Value.StrVal!;
            else if (k == "annotation") iAnn = i;
            else if (k == "identifier") iId = i;
            else if (k == "expression") iEx = i;
            else if (k == "binds") iBs = i;
        }
        if (bt == "NonRec") return new BindNonRec(new TastBinding(DecodeAnnImp(modName, tt, ps[iAnn].Value, true), ps[iId].Value.StrVal!, DecodeExprImp(modName, tt, ps[iEx].Value)));
        var ba = ps[iBs].Value.ArrVal!;
        var items = ba.Length == 0 ? Array.Empty<TastBinding>() : new TastBinding[ba.Length];
        for (int i = 0; i < ba.Length; i++)
        {
            var ip = ba[i].ObjVal!;
            int ia = -1, ii = -1, ie = -1;
            for (int j = 0; j < ip.Length; j++) { if (ip[j].Key == "annotation") ia = j; else if (ip[j].Key == "identifier") ii = j; else if (ip[j].Key == "expression") ie = j; }
            items[i] = new TastBinding(DecodeAnnImp(modName, tt, ip[ia].Value, true), ip[ii].Value.StrVal!, DecodeExprImp(modName, tt, ip[ie].Value));
        }
        return new BindRec(items);
    }

    private static TastModule DecodeModuleImp(ImpNode root)
    {
        var ps = root.ObjVal!;
        int iTT = -1, iMN = -1, iMP = -1, iSp = -1, iIm = -1, iEx = -1, iRe = -1, iDD = -1, iCD = -1, iDc = -1, iFr = -1, iFA = -1, iCm = -1;
        for (int i = 0; i < ps.Length; i++)
        {
            string k = ps[i].Key;
            if (k == "typeTable") iTT = i;
            else if (k == "moduleName") iMN = i;
            else if (k == "modulePath") iMP = i;
            else if (k == "sourceSpan") iSp = i;
            else if (k == "imports") iIm = i;
            else if (k == "exports") iEx = i;
            else if (k == "reExports") iRe = i;
            else if (k == "dataDecls") iDD = i;
            else if (k == "classDecls") iCD = i;
            else if (k == "decls") iDc = i;
            else if (k == "foreign") iFr = i;
            else if (k == "foreignAnnotations") iFA = i;
            else if (k == "comments") iCm = i;
        }

        TastType[] tt = Array.Empty<TastType>();
        if (iTT >= 0 && ps[iTT].Value.Kind == ImpKind.Array)
        {
            var ta = ps[iTT].Value.ArrVal!;
            var refs = new TypeRef[ta.Length];
            for (int i = 0; i < ta.Length; i++) refs[i] = ParseTypeRefImp(ta[i]);
            tt = ResolveTypeTable(refs);
        }

        string name = JoinModNameImp(ps[iMN].Value);
        string path = ps[iMP].Value.StrVal!;

        var sp = ps[iSp].Value.ObjVal!;
        int sL = 0, sC = 0, eL = 0, eC = 0;
        for (int i = 0; i < sp.Length; i++)
        {
            if (sp[i].Key == "start") { var a = sp[i].Value.ArrVal!; sL = DecodeIntImp(a[0]); sC = DecodeIntImp(a[1]); }
            else if (sp[i].Key == "end") { var a = sp[i].Value.ArrVal!; eL = DecodeIntImp(a[0]); eC = DecodeIntImp(a[1]); }
        }
        var span = new TastSpan(path, new TastPos(sL, sC), new TastPos(eL, eC));

        var ima = ps[iIm].Value.ArrVal!;
        var imports = ima.Length == 0 ? Array.Empty<TastImport>() : new TastImport[ima.Length];
        for (int i = 0; i < ima.Length; i++)
        {
            var ip = ima[i].ObjVal!;
            int ia = -1, im = -1;
            for (int j = 0; j < ip.Length; j++) { if (ip[j].Key == "annotation") ia = j; else if (ip[j].Key == "moduleName") im = j; }
            imports[i] = new TastImport(DecodeAnnImp(name, tt, ip[ia].Value, true), JoinModNameImp(ip[im].Value));
        }

        string[] exports = ReadStrArrayImp(ps[iEx].Value);

        var rep = ps[iRe].Value.ObjVal!;
        var reProps = new List<ImpProp>(rep);
        reProps.Sort((a, b) => string.CompareOrdinal(a.Key, b.Key));
        var reList = new List<TastReExport>();
        for (int i = 0; i < reProps.Count; i++)
        {
            var ids = reProps[i].Value.ArrVal!;
            for (int j = 0; j < ids.Length; j++) reList.Add(new TastReExport(reProps[i].Key, ids[j].StrVal!));
        }

        TastDataDecl[] dataDecls = Array.Empty<TastDataDecl>();
        if (iDD >= 0 && ps[iDD].Value.Kind == ImpKind.Array && ps[iDD].Value.ArrVal!.Length > 0)
        {
            var dda = ps[iDD].Value.ArrVal!;
            dataDecls = new TastDataDecl[dda.Length];
            for (int i = 0; i < dda.Length; i++)
            {
                var dp = dda[i].ObjVal!;
                string? dn = null, dtn = null; string[]? dv = null, dtv = null; int ic = -1;
                for (int j = 0; j < dp.Length; j++)
                {
                    if (dp[j].Key == "name" && dp[j].Value.Kind != ImpKind.Null) dn = dp[j].Value.StrVal;
                    else if (dp[j].Key == "typeName") dtn = dp[j].Value.StrVal;
                    else if (dp[j].Key == "vars" && dp[j].Value.Kind != ImpKind.Null) dv = ReadStrArrayImp(dp[j].Value);
                    else if (dp[j].Key == "typeVars" && dp[j].Value.Kind != ImpKind.Null) dtv = ReadStrArrayImp(dp[j].Value);
                    else if (dp[j].Key == "constructors") ic = j;
                }
                var ca = dp[ic].Value.ArrVal!;
                var ctors = ca.Length == 0 ? Array.Empty<TastDataCtor>() : new TastDataCtor[ca.Length];
                for (int j = 0; j < ca.Length; j++)
                {
                    var cp = ca[j].ObjVal!;
                    string? cn = null, ctn = null; int[]? cf = null, cft = null;
                    for (int m = 0; m < cp.Length; m++)
                    {
                        if (cp[m].Key == "name" && cp[m].Value.Kind != ImpKind.Null) cn = cp[m].Value.StrVal;
                        else if (cp[m].Key == "constructorName") ctn = cp[m].Value.StrVal;
                        else if (cp[m].Key == "fields" && cp[m].Value.Kind != ImpKind.Null) cf = ReadIntArrayImp(cp[m].Value);
                        else if (cp[m].Key == "fieldTypes" && cp[m].Value.Kind != ImpKind.Null) cft = ReadIntArrayImp(cp[m].Value);
                    }
                    int[] chosen = cf ?? cft ?? Array.Empty<int>();
                    var ftys = chosen.Length == 0 ? Array.Empty<TastType>() : new TastType[chosen.Length];
                    for (int m = 0; m < chosen.Length; m++) ftys[m] = tt[chosen[m]];
                    ctors[j] = new TastDataCtor(cn ?? ctn!, ftys);
                }
                dataDecls[i] = new TastDataDecl(dn ?? dtn!, dv ?? dtv ?? Array.Empty<string>(), ctors);
            }
        }

        TastClassDecl[] classDecls = Array.Empty<TastClassDecl>();
        if (iCD >= 0 && ps[iCD].Value.Kind == ImpKind.Array && ps[iCD].Value.ArrVal!.Length > 0)
        {
            var cda = ps[iCD].Value.ArrVal!;
            classDecls = new TastClassDecl[cda.Length];
            for (int i = 0; i < cda.Length; i++)
            {
                var cp = cda[i].ObjVal!;
                string cn = string.Empty; string[] vars = Array.Empty<string>(); int isc = -1, im = -1;
                for (int j = 0; j < cp.Length; j++)
                {
                    if (cp[j].Key == "name") cn = cp[j].Value.StrVal!;
                    else if (cp[j].Key == "vars" && cp[j].Value.Kind != ImpKind.Null) vars = ReadStrArrayImp(cp[j].Value);
                    else if (cp[j].Key == "superclasses") isc = j;
                    else if (cp[j].Key == "methods") im = j;
                }
                var sca = cp[isc].Value.ArrVal!;
                var scs = sca.Length == 0 ? Array.Empty<TConstraint>() : new TConstraint[sca.Length];
                for (int j = 0; j < sca.Length; j++)
                {
                    var sp2 = sca[j].ObjVal!;
                    string[] sfqn = Array.Empty<string>(); int[] sargs = Array.Empty<int>();
                    for (int m = 0; m < sp2.Length; m++) { if (sp2[m].Key == "fqn") sfqn = ReadStrArrayImp(sp2[m].Value); else if (sp2[m].Key == "args") sargs = ReadIntArrayImp(sp2[m].Value); }
                    var atys = sargs.Length == 0 ? Array.Empty<TastType>() : new TastType[sargs.Length];
                    for (int m = 0; m < sargs.Length; m++) atys[m] = tt[sargs[m]];
                    scs[j] = new TConstraint(sfqn, atys);
                }
                var ma = cp[im].Value.ArrVal!;
                var ms = ma.Length == 0 ? Array.Empty<TastMethod>() : new TastMethod[ma.Length];
                for (int j = 0; j < ma.Length; j++)
                {
                    var mp = ma[j].ObjVal!;
                    string mn = string.Empty; int mt = 0;
                    for (int m = 0; m < mp.Length; m++) { if (mp[m].Key == "name") mn = mp[m].Value.StrVal!; else if (mp[m].Key == "type") mt = DecodeIntImp(mp[m].Value); }
                    ms[j] = new TastMethod(mn, tt[mt]);
                }
                classDecls[i] = new TastClassDecl(cn, vars, scs, ms);
            }
        }

        var dca = ps[iDc].Value.ArrVal!;
        var decls = dca.Length == 0 ? Array.Empty<TastBind>() : new TastBind[dca.Length];
        for (int i = 0; i < dca.Length; i++) decls[i] = DecodeBindImp(name, tt, dca[i]);

        Dictionary<string, TastType?>? fAnnMap = null;
        if (iFA >= 0 && ps[iFA].Value.Kind == ImpKind.Object)
        {
            var fap = ps[iFA].Value.ObjVal!;
            fAnnMap = new Dictionary<string, TastType?>(fap.Length, StringComparer.Ordinal);
            for (int i = 0; i < fap.Length; i++) fAnnMap[fap[i].Key] = DecodeAnnImp(name, tt, fap[i].Value, false).Type;
        }
        var fra = ps[iFr].Value.ArrVal!;
        var foreignArr = fra.Length == 0 ? Array.Empty<TastForeign>() : new TastForeign[fra.Length];
        for (int i = 0; i < fra.Length; i++)
        {
            string fid = fra[i].StrVal!;
            TastType? fty = (fAnnMap is not null && fAnnMap.TryGetValue(fid, out var t)) ? t : null;
            foreignArr[i] = new TastForeign(fid, fty);
        }
        Array.Sort(foreignArr, static (a, b) => string.CompareOrdinal(a.Id, b.Id));

        var cma = ps[iCm].Value.ArrVal!;
        var comments = cma.Length == 0 ? Array.Empty<TastComment>() : new TastComment[cma.Length];
        for (int i = 0; i < cma.Length; i++)
        {
            var cp = cma[i].ObjVal![0];
            comments[i] = new TastComment(cp.Key, cp.Value.StrVal!);
        }

        return new TastModule(name, path, span, imports, exports, reList.ToArray(), dataDecls, classDecls, decls, foreignArr, comments);
    }

    private static TastModule DecodeTextImp(string text)
    {
        var reader = new ImpReader(text);
        return reader.ReadModuleDirect();
    }

    // -------------------------------------------------------------------------
    // Corpus discovery + harness (matching JsonTypedAst.cs / py_tast.py)
    // -------------------------------------------------------------------------
    private static string ResolveCorpusPath()
    {
        string? envPath = Environment.GetEnvironmentVariable("DIAG_CORPUS");
        if (!string.IsNullOrEmpty(envPath)) return envPath;
        string relGz = Path.Combine("test", "fixtures", "json-typed-ast", "tast-corpus.json.gz");
        string? dir = Environment.CurrentDirectory;
        while (!string.IsNullOrEmpty(dir))
        {
            string candidate = Path.Combine(dir, relGz);
            if (File.Exists(candidate)) return candidate;
            dir = Path.GetDirectoryName(dir);
        }
        throw new FileNotFoundException("Could not locate test/fixtures/json-typed-ast/tast-corpus.json.gz (set DIAG_CORPUS).");
    }

    private static string ReadCorpusText(string path)
    {
        if (path.EndsWith(".gz", StringComparison.OrdinalIgnoreCase))
        {
            using var fs = File.OpenRead(path);
            using var gz = new GZipStream(fs, CompressionMode.Decompress);
            using var sr = new StreamReader(gz, Encoding.UTF8);
            return sr.ReadToEnd();
        }
        return File.ReadAllText(path, Encoding.UTF8);
    }

    public static int Main(string[] args)
    {
        string mode = args.Length > 0 ? args[0] : "ffi";
        if (mode != "ffi" && mode != "fficc")
        {
            Console.Error.WriteLine("Usage: CsTast <ffi|fficc>");
            return 1;
        }

        string corpusPath = ResolveCorpusPath();
        string rawCorpus = ReadCorpusText(corpusPath);

        var contents = new List<string>();
        using (var doc = JsonDocument.Parse(rawCorpus))
        {
            foreach (var item in doc.RootElement.EnumerateArray())
            {
                contents.Add(item.GetProperty("contents").GetString() ?? string.Empty);
            }
        }

        int n = contents.Count;
        var expectedJson = new string[n];
        var expectedAst = new string[n];
        var parsedFp = mode == "ffi" ? new JsonVal[n] : null;
        var parsedImp = mode == "fficc" ? new ImpNode[n] : null;

        for (int i = 0; i < n; i++)
        {
            expectedJson[i] = CanonicalHashRawJson(contents[i]);
            if (mode == "ffi")
            {
                var p = ParseFp(contents[i]);
                parsedFp![i] = p;
                if (CanonicalHashJsonVal(p) != expectedJson[i])
                {
                    throw new InvalidOperationException($"FP parse hash mismatch at module {i}");
                }
                expectedAst[i] = FingerprintModule(DecodeModuleFp(p));
            }
            else
            {
                var p = ParseImp(contents[i]);
                parsedImp![i] = p;
                if (CanonicalHashImpNode(p) != expectedJson[i])
                {
                    throw new InvalidOperationException($"Imp parse hash mismatch at module {i}");
                }
                string hDec = FingerprintModule(DecodeModuleImp(p));
                string hComb = FingerprintModule(DecodeTextImp(contents[i]));
                if (hDec != hComb)
                {
                    throw new InvalidOperationException($"Imp decode vs combined mismatch at module {i}");
                }
                expectedAst[i] = hDec;
            }
        }

        string expectedPath = Path.Combine(Path.GetDirectoryName(Path.GetFullPath(corpusPath))!, "expected.json");
        if (File.Exists(expectedPath))
        {
            using var expDoc = JsonDocument.Parse(File.ReadAllText(expectedPath, Encoding.UTF8));
            var expFps = expDoc.RootElement.GetProperty("fingerprints");
            var expJfps = expDoc.RootElement.GetProperty("json_fingerprints");
            if (expFps.GetArrayLength() != n || expJfps.GetArrayLength() != n)
            {
                throw new InvalidOperationException("expected.json length mismatch");
            }
            for (int i = 0; i < n; i++)
            {
                string wantJson = expJfps[i].GetString()!;
                string wantAst = expFps[i].GetString()!;
                if (expectedJson[i] != wantJson)
                {
                    throw new InvalidOperationException($"JSON fingerprint mismatch at module {i}: got {expectedJson[i]}, want {wantJson}");
                }
                if (expectedAst[i] != wantAst)
                {
                    throw new InvalidOperationException($"AST fingerprint mismatch at module {i}: got {expectedAst[i]}, want {wantAst}");
                }
            }
        }

        string? requested = Environment.GetEnvironmentVariable("DIAG_PHASES");
        string[] phaseOrder = string.IsNullOrEmpty(requested)
            ? new[] { "parse", "decode", "combined" }
            : requested.Split(',');
        var seen = new HashSet<string>();
        for (int i = 0; i < phaseOrder.Length; i++)
        {
            string p = phaseOrder[i].Trim();
            phaseOrder[i] = p;
            if (!seen.Add(p) || (p != "parse" && p != "decode" && p != "combined"))
            {
                throw new InvalidOperationException("invalid DIAG_PHASES");
            }
        }

        var phaseSamples = new Dictionary<string, List<(double TimeUs, long AllocBytes)>>();
        var phaseBest = new Dictionary<string, double>();

        foreach (string phase in phaseOrder)
        {
            var samples = new List<(double, long)>();
            double best = double.MaxValue;

            for (int pass = 0; pass < 7; pass++)
            {
                var results = new object[n];
                long allocBefore = GC.GetTotalAllocatedBytes(true);
                long start = Stopwatch.GetTimestamp();
                for (int i = 0; i < n; i++)
                {
                    object res;
                    if (mode == "ffi")
                    {
                        res = phase switch
                        {
                            "parse" => ParseFp(contents[i]),
                            "decode" => DecodeModuleFp(parsedFp![i]),
                            "combined" => DecodeTextFp(contents[i]),
                            _ => throw new InvalidOperationException("unknown phase " + phase),
                        };
                    }
                    else
                    {
                        res = phase switch
                        {
                            "parse" => ParseImp(contents[i]),
                            "decode" => DecodeModuleImp(parsedImp![i]),
                            "combined" => DecodeTextImp(contents[i]),
                            _ => throw new InvalidOperationException("unknown phase " + phase),
                        };
                    }
                    results[i] = res;
                    Volatile.Write(ref _sink, res);
                }
                double elapsed = (Stopwatch.GetTimestamp() - start) * TicksToMicros;
                long allocAfter = GC.GetTotalAllocatedBytes(true);

                for (int i = 0; i < n; i++)
                {
                    string actual;
                    string expected = phase == "parse" ? expectedJson[i] : expectedAst[i];
                    if (mode == "ffi")
                    {
                        actual = phase == "parse"
                            ? CanonicalHashJsonVal((JsonVal)results[i])
                            : FingerprintModule((TastModule)results[i]);
                    }
                    else
                    {
                        actual = phase == "parse"
                            ? CanonicalHashImpNode((ImpNode)results[i])
                            : FingerprintModule((TastModule)results[i]);
                    }
                    if (actual != expected)
                    {
                        throw new InvalidOperationException($"Unstable {phase} output at module {i}");
                    }
                }

                if (pass >= 2)
                {
                    if (elapsed < best) best = elapsed;
                    samples.Add((elapsed, allocAfter - allocBefore));
                }
            }

            phaseSamples[phase] = samples;
            phaseBest[phase] = best;
        }

        using var ms = new MemoryStream();
        using (var w = new Utf8JsonWriter(ms, new JsonWriterOptions { Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping }))
        {
            w.WriteStartObject();
            w.WriteString("backend", "sharpurs-" + mode);
            w.WriteStartArray("phase_order");
            foreach (string p in phaseOrder) w.WriteStringValue(p);
            w.WriteEndArray();
            w.WriteNumber("modules", n);
            w.WriteStartArray("fingerprints");
            foreach (var fp in expectedAst) w.WriteStringValue(fp);
            w.WriteEndArray();
            w.WriteStartArray("json_fingerprints");
            foreach (var fp in expectedJson) w.WriteStringValue(fp);
            w.WriteEndArray();
            w.WriteStartObject("phases");
            foreach (string phase in phaseOrder)
            {
                w.WriteStartObject(phase);
                w.WriteStartArray("samples");
                foreach (var (timeUs, allocBytes) in phaseSamples[phase])
                {
                    w.WriteStartObject();
                    w.WriteNumber("time_us", timeUs);
                    w.WriteNumber("allocated_bytes", allocBytes);
                    w.WriteEndObject();
                }
                w.WriteEndArray();
                w.WriteNumber("time_us", phaseBest[phase]);
                w.WriteEndObject();
            }
            w.WriteEndObject();
            w.WriteString("dotnet", RuntimeInformation.FrameworkDescription);
            w.WriteEndObject();
        }

        Console.WriteLine(Encoding.UTF8.GetString(ms.ToArray()));
        return 0;
    }
}
