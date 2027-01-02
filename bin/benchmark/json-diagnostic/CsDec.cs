#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Text;
using System.Text.Encodings.Web;
using System.Text.Json;
using System.Threading;

namespace JsonDiagnosticDec;

public static class CsDec
{
    private static readonly double TicksToMicros = 1_000_000.0 / Stopwatch.Frequency;
    private static readonly JsonDocumentOptions DocOptions = new JsonDocumentOptions { MaxDepth = 4096 };
    private static object? _sink;

    // -------------------------------------------------------------------------
    // Shared exact Argonaut JsonDecodeError model (for 17/17 SHA-256 oracle match)
    // -------------------------------------------------------------------------
    private abstract record DecodeErr;
    private sealed record ErrTypeMismatch(string Expected) : DecodeErr;
    private sealed record ErrAtKey(string Key, DecodeErr Inner) : DecodeErr;
    private sealed record ErrAtIndex(int Index, DecodeErr Inner) : DecodeErr;
    private sealed record ErrNamed(string Name, DecodeErr Inner) : DecodeErr;
    private sealed record ErrMissingValue : DecodeErr
    {
        public static readonly ErrMissingValue Instance = new();
    }

    private static string PrintDecodeError(DecodeErr err)
    {
        var sb = new StringBuilder(128);
        sb.Append("An error occurred while decoding a JSON value:\n");
        AppendErr(err, sb);
        return sb.ToString();
    }

    private static void AppendErr(DecodeErr err, StringBuilder sb)
    {
        switch (err)
        {
            case ErrTypeMismatch tm:
                sb.Append("  Expected value of type '").Append(tm.Expected).Append("'.");
                break;
            case ErrAtIndex ai:
                sb.Append("  At array index ").Append(ai.Index.ToString(CultureInfo.InvariantCulture)).Append(":\n");
                AppendErr(ai.Inner, sb);
                break;
            case ErrAtKey ak:
                sb.Append("  At object key '").Append(ak.Key).Append("':\n");
                AppendErr(ak.Inner, sb);
                break;
            case ErrNamed nm:
                sb.Append("  Under '").Append(nm.Name).Append("':\n");
                AppendErr(nm.Inner, sb);
                break;
            case ErrMissingValue:
                sb.Append("  No value was found.");
                break;
        }
    }

    // -------------------------------------------------------------------------
    // Canonical JSON writer + SHA-256 (matching JsonDecoding.cs bit-for-bit)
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
    // FP-style C# FFI: immutable JSON DOM + recursive-descent parser + Either combinators
    // -------------------------------------------------------------------------
    private abstract record JsonVal;
    private sealed record JNull : JsonVal
    {
        public static readonly JNull Instance = new();
    }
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

        public FpParser(string src)
        {
            _src = src;
            _pos = 0;
        }

        public JsonVal ParseDocument()
        {
            SkipWs();
            JsonVal val = ParseValue();
            SkipWs();
            if (_pos != _src.Length) throw new FormatException("Trailing characters after JSON value");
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
                _ => throw new FormatException($"Unexpected char '{c}' at {_pos}")
            };
        }

        private JsonVal ParseLit(string lit, JsonVal res)
        {
            if (_pos + lit.Length > _src.Length || !_src.AsSpan(_pos, lit.Length).SequenceEqual(lit.AsSpan()))
                throw new FormatException($"Expected '{lit}'");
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
                if (c == '"')
                {
                    string plain = _src.Substring(start, _pos - start);
                    _pos++;
                    return plain;
                }
                if (c == '\\') break;
                if (c < 0x20) throw new FormatException("Unescaped control char");
                _pos++;
            }
            var sb = new StringBuilder(_pos - start + 16);
            sb.Append(_src, start, _pos - start);
            while (_pos < _src.Length)
            {
                char c = _src[_pos];
                if (c == '"')
                {
                    _pos++;
                    return sb.ToString();
                }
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
                        default: throw new FormatException("Invalid escape sequence");
                    }
                }
                else if (c < 0x20)
                {
                    throw new FormatException("Unescaped control char");
                }
                else
                {
                    int segStart = _pos;
                    while (_pos < _src.Length)
                    {
                        char k = _src[_pos];
                        if (k == '"' || k == '\\' || k < 0x20) break;
                        _pos++;
                    }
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
            else if (_src[_pos] >= '1' && _src[_pos] <= '9')
            {
                _pos++;
                while (_pos < _src.Length && _src[_pos] >= '0' && _src[_pos] <= '9') _pos++;
            }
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
            _pos++;
            SkipWs();
            if (_pos < _src.Length && _src[_pos] == ']')
            {
                _pos++;
                return new JArr(ImmutableArray<JsonVal>.Empty);
            }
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
            _pos++;
            SkipWs();
            if (_pos < _src.Length && _src[_pos] == '}')
            {
                _pos++;
                return new JObj(ImmutableDictionary<string, JsonVal>.Empty);
            }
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
        var sb = new StringBuilder(256);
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
                for (int i = 0; i < a.Items.Length; i++)
                {
                    if (i > 0) sb.Append(',');
                    WriteCanonicalJsonVal(a.Items[i], sb);
                }
                sb.Append(']');
                break;
            case JObj o:
            {
                var keys = new List<string>(o.Fields.Keys);
                keys.Sort(StringComparer.Ordinal);
                sb.Append('{');
                for (int i = 0; i < keys.Count; i++)
                {
                    if (i > 0) sb.Append(',');
                    WriteJsonString(keys[i], sb);
                    sb.Append(':');
                    WriteCanonicalJsonVal(o.Fields[keys[i]], sb);
                }
                sb.Append('}');
                break;
            }
        }
    }

    // Immutable FP domain records
    private sealed record ProfileFp(string City, string? Note, ImmutableArray<double> Scores);
    private sealed record UserFp(int Id, string Name, bool Active, ProfileFp? Profile, ImmutableArray<string> Tags);
    private sealed record ItemFp(string Sku, int Quantity, double Price);
    private abstract record EventFp;
    private sealed record ViewEventFp(string Path, int? Duration) : EventFp;
    private sealed record PurchaseEventFp(int OrderId, ImmutableArray<ItemFp> Items) : EventFp;
    private sealed record PayloadFp(int Version, string? Next, ImmutableArray<UserFp> Users, ImmutableArray<EventFp> Events);

    // Functional Either-style DecodeResult<T> and combinators
    private readonly struct Either<T>
    {
        public readonly bool IsRight;
        public readonly T Value;
        public readonly DecodeErr? Error;

        private Either(bool isRight, T value, DecodeErr? error)
        {
            IsRight = isRight;
            Value = value;
            Error = error;
        }

        public static Either<T> Right(T value) => new(true, value, null);
        public static Either<T> Left(DecodeErr err) => new(false, default!, err);

        public Either<U> Bind<U>(Func<T, Either<U>> f) =>
            IsRight ? f(Value) : Either<U>.Left(Error!);

        public Either<U> Map<U>(Func<T, U> f) =>
            IsRight ? Either<U>.Right(f(Value)) : Either<U>.Left(Error!);
    }

    private static Either<IReadOnlyDictionary<string, JsonVal>> DObj(JsonVal v) =>
        v is JObj o ? Either<IReadOnlyDictionary<string, JsonVal>>.Right(o.Fields)
                    : Either<IReadOnlyDictionary<string, JsonVal>>.Left(new ErrTypeMismatch("Object"));

    private static Either<string> DStr(JsonVal v) =>
        v is JStr s ? Either<string>.Right(s.Value)
                    : Either<string>.Left(new ErrTypeMismatch("String"));

    private static Either<bool> DBool(JsonVal v) =>
        v is JBool b ? Either<bool>.Right(b.Value)
                     : Either<bool>.Left(new ErrTypeMismatch("Boolean"));

    private static Either<double> DNum(JsonVal v) =>
        v is JNum n && double.IsFinite(n.Value)
            ? Either<double>.Right(n.Value)
            : Either<double>.Left(new ErrTypeMismatch("Number"));

    private static Either<int> DInt(JsonVal v)
    {
        if (v is not JNum n || !double.IsFinite(n.Value))
        {
            return Either<int>.Left(new ErrTypeMismatch("Number"));
        }
        double d = n.Value;
        if (Math.Floor(d) != d || d < -2147483648.0 || d > 2147483647.0)
        {
            return Either<int>.Left(new ErrTypeMismatch("Integer"));
        }
        return Either<int>.Right((int)d);
    }

    private static Either<T> Req<T>(IReadOnlyDictionary<string, JsonVal> o, string key, Func<JsonVal, Either<T>> dec)
    {
        if (!o.TryGetValue(key, out var raw))
        {
            return Either<T>.Left(new ErrAtKey(key, ErrMissingValue.Instance));
        }
        var r = dec(raw);
        return r.IsRight ? r : Either<T>.Left(new ErrAtKey(key, r.Error!));
    }

    private static Either<T?> OptRef<T>(IReadOnlyDictionary<string, JsonVal> o, string key, Func<JsonVal, Either<T>> dec)
        where T : class
    {
        if (!o.TryGetValue(key, out var raw) || raw is JNull)
        {
            return Either<T?>.Right(null);
        }
        var r = dec(raw);
        return r.IsRight ? Either<T?>.Right(r.Value) : Either<T?>.Left(new ErrAtKey(key, r.Error!));
    }

    private static Either<int?> OptInt(IReadOnlyDictionary<string, JsonVal> o, string key)
    {
        if (!o.TryGetValue(key, out var raw) || raw is JNull)
        {
            return Either<int?>.Right(null);
        }
        var r = DInt(raw);
        return r.IsRight ? Either<int?>.Right(r.Value) : Either<int?>.Left(new ErrAtKey(key, r.Error!));
    }

    private static Either<ImmutableArray<T>> TraverseArr<T>(JsonVal v, Func<JsonVal, Either<T>> dec)
    {
        if (v is not JArr arr)
        {
            return Either<ImmutableArray<T>>.Left(new ErrTypeMismatch("Array"));
        }
        var builder = ImmutableArray.CreateBuilder<T>(arr.Items.Length);
        for (int i = 0; i < arr.Items.Length; i++)
        {
            var r = dec(arr.Items[i]);
            if (!r.IsRight)
            {
                return Either<ImmutableArray<T>>.Left(new ErrNamed("Array", new ErrAtIndex(i, r.Error!)));
            }
            builder.Add(r.Value);
        }
        return Either<ImmutableArray<T>>.Right(builder.MoveToImmutable());
    }

    private static Either<ProfileFp> DecodeProfileFp(JsonVal v) =>
        DObj(v).Bind(o =>
            Req(o, "city", DStr).Bind(city =>
            OptRef(o, "note", DStr).Bind(note =>
            Req(o, "scores", xs => TraverseArr(xs, DNum)).Map(scores =>
                new ProfileFp(city, note, scores)))));

    private static Either<UserFp> DecodeUserFp(JsonVal v) =>
        DObj(v).Bind(o =>
            Req(o, "active", DBool).Bind(active =>
            Req(o, "id", DInt).Bind(id =>
            Req(o, "name", DStr).Bind(name =>
            OptRef(o, "profile", DecodeProfileFp).Bind(profile =>
            Req(o, "tags", xs => TraverseArr(xs, DStr)).Map(tags =>
                new UserFp(id, name, active, profile, tags)))))));

    private static Either<ItemFp> DecodeItemFp(JsonVal v) =>
        DObj(v).Bind(o =>
            Req(o, "price", DNum).Bind(price =>
            Req(o, "quantity", DInt).Bind(quantity =>
            Req(o, "sku", DStr).Map(sku =>
                new ItemFp(sku, quantity, price)))));

    private static Either<EventFp> DecodeEventFp(JsonVal v) =>
        DObj(v).Bind(o =>
            Req(o, "tag", DStr).Bind<EventFp>(tag =>
                tag switch
                {
                    "view" => Req(o, "path", DStr).Bind(path =>
                        OptInt(o, "duration").Map<EventFp>(duration =>
                            new ViewEventFp(path, duration))),
                    "purchase" => Req(o, "orderId", DInt).Bind(orderId =>
                        Req(o, "items", xs => TraverseArr(xs, DecodeItemFp)).Map<EventFp>(items =>
                            new PurchaseEventFp(orderId, items))),
                    _ => Either<EventFp>.Left(new ErrTypeMismatch("Event tag"))
                }));

    private static Either<PayloadFp> DecodePayloadFp(JsonVal v) =>
        DObj(v).Bind(o =>
            Req(o, "events", xs => TraverseArr(xs, DecodeEventFp)).Bind(events =>
            OptRef(o, "next", DStr).Bind(next =>
            Req(o, "users", xs => TraverseArr(xs, DecodeUserFp)).Bind(users =>
            Req(o, "version", DInt).Map(version =>
                new PayloadFp(version, next, users, events))))));

    private static Either<PayloadFp> DecodeTextFp(string text) =>
        DecodePayloadFp(ParseFp(text));

    private static string FingerprintFp(Either<PayloadFp> res)
    {
        var sb = new StringBuilder(512);
        if (!res.IsRight)
        {
            sb.Append("{\"error\":");
            WriteJsonString(PrintDecodeError(res.Error!), sb);
            sb.Append('}');
            return Sha256Hex(sb.ToString());
        }
        var p = res.Value;
        sb.Append("{\"value\":{\"events\":[");
        for (int i = 0; i < p.Events.Length; i++)
        {
            if (i > 0) sb.Append(',');
            switch (p.Events[i])
            {
                case ViewEventFp vw:
                    sb.Append("{\"duration\":");
                    if (vw.Duration.HasValue) sb.Append(vw.Duration.Value.ToString(CultureInfo.InvariantCulture));
                    else sb.Append("null");
                    sb.Append(",\"path\":");
                    WriteJsonString(vw.Path, sb);
                    sb.Append(",\"tag\":\"view\"}");
                    break;
                case PurchaseEventFp pu:
                    sb.Append("{\"items\":[");
                    for (int j = 0; j < pu.Items.Length; j++)
                    {
                        if (j > 0) sb.Append(',');
                        var it = pu.Items[j];
                        sb.Append("{\"price\":");
                        WriteJsNumber(it.Price, sb);
                        sb.Append(",\"quantity\":");
                        sb.Append(it.Quantity.ToString(CultureInfo.InvariantCulture));
                        sb.Append(",\"sku\":");
                        WriteJsonString(it.Sku, sb);
                        sb.Append('}');
                    }
                    sb.Append("],\"orderId\":");
                    sb.Append(pu.OrderId.ToString(CultureInfo.InvariantCulture));
                    sb.Append(",\"tag\":\"purchase\"}");
                    break;
            }
        }
        sb.Append("],\"next\":");
        if (p.Next is not null) WriteJsonString(p.Next, sb);
        else sb.Append("null");
        sb.Append(",\"users\":[");
        for (int i = 0; i < p.Users.Length; i++)
        {
            if (i > 0) sb.Append(',');
            var u = p.Users[i];
            sb.Append("{\"active\":");
            sb.Append(u.Active ? "true" : "false");
            sb.Append(",\"id\":");
            sb.Append(u.Id.ToString(CultureInfo.InvariantCulture));
            sb.Append(",\"name\":");
            WriteJsonString(u.Name, sb);
            sb.Append(",\"profile\":");
            if (u.Profile is null)
            {
                sb.Append("null");
            }
            else
            {
                sb.Append("{\"city\":");
                WriteJsonString(u.Profile.City, sb);
                sb.Append(",\"note\":");
                if (u.Profile.Note is not null) WriteJsonString(u.Profile.Note, sb);
                else sb.Append("null");
                sb.Append(",\"scores\":[");
                for (int j = 0; j < u.Profile.Scores.Length; j++)
                {
                    if (j > 0) sb.Append(',');
                    WriteJsNumber(u.Profile.Scores[j], sb);
                }
                sb.Append("]}");
            }
            sb.Append(",\"tags\":[");
            for (int j = 0; j < u.Tags.Length; j++)
            {
                if (j > 0) sb.Append(',');
                WriteJsonString(u.Tags[j], sb);
            }
            sb.Append("]}");
        }
        sb.Append("],\"version\":");
        sb.Append(p.Version.ToString(CultureInfo.InvariantCulture));
        sb.Append("}}");
        return Sha256Hex(sb.ToString());
    }

    // -------------------------------------------------------------------------
    // Imperative C# FFI: flat-array UTF-16 DOM + single-pass streaming decoder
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

    private sealed class ProfileImp
    {
        public string City = string.Empty;
        public string? Note;
        public List<double> Scores = new();
    }

    private sealed class UserImp
    {
        public int Id;
        public string Name = string.Empty;
        public bool Active;
        public ProfileImp? Profile;
        public List<string> Tags = new();
    }

    private sealed class ItemImp
    {
        public string Sku = string.Empty;
        public int Quantity;
        public double Price;
    }

    private sealed class EventImp
    {
        public bool IsPurchase;
        public string Path = string.Empty;
        public int? Duration;
        public int OrderId;
        public List<ItemImp>? Items;
    }

    private sealed class PayloadImp
    {
        public int Version;
        public string? Next;
        public List<UserImp> Users = new();
        public List<EventImp> Events = new();
    }

    private sealed class ImpResult
    {
        public PayloadImp? Payload;
        public DecodeErr? Error;
    }

    private ref struct ImpParser
    {
        private readonly ReadOnlySpan<char> _src;
        private readonly string _str;
        private int _pos;

        public ImpParser(string src)
        {
            _src = src.AsSpan();
            _str = src;
            _pos = 0;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private void SkipWs()
        {
            var s = _src;
            int p = _pos;
            int len = s.Length;
            while (p < len)
            {
                char c = s[p];
                if (c == ' ' || c == '\t' || c == '\n' || c == '\r') p++;
                else break;
            }
            _pos = p;
        }

        private int ParseHex4()
        {
            if (_pos + 4 > _src.Length) throw new FormatException("Truncated unicode escape");
            int val = 0;
            for (int i = 0; i < 4; i++)
            {
                char c = _src[_pos + i];
                int d = c >= '0' && c <= '9' ? c - '0'
                      : c >= 'a' && c <= 'f' ? c - 'a' + 10
                      : c >= 'A' && c <= 'F' ? c - 'A' + 10
                      : throw new FormatException("Invalid hex digit");
                val = (val << 4) | d;
            }
            _pos += 4;
            return val;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private string ParseString()
        {
            var s = _src;
            int p = _pos;
            if (p >= s.Length || s[p] != '"') throw new FormatException("Expected string");
            p++;
            int start = p;
            int len = s.Length;
            while (p < len)
            {
                char c = s[p];
                if (c == '"')
                {
                    string plain = _str.Substring(start, p - start);
                    _pos = p + 1;
                    return plain;
                }
                if (c == '\\') break;
                if (c < 0x20) throw new FormatException("Unescaped control char");
                p++;
            }
            var sb = new StringBuilder(p - start + 16);
            sb.Append(_str, start, p - start);
            _pos = p;
            while (_pos < len)
            {
                char c = s[_pos];
                if (c == '"')
                {
                    _pos++;
                    return sb.ToString();
                }
                if (c == '\\')
                {
                    _pos++;
                    if (_pos >= len) throw new FormatException("Unterminated escape");
                    char esc = s[_pos++];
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
                else if (c < 0x20)
                {
                    throw new FormatException("Unescaped control char");
                }
                else
                {
                    int segStart = _pos;
                    while (_pos < len)
                    {
                        char k = s[_pos];
                        if (k == '"' || k == '\\' || k < 0x20) break;
                        _pos++;
                    }
                    sb.Append(_str, segStart, _pos - segStart);
                }
            }
            throw new FormatException("Unterminated string");
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private ReadOnlySpan<char> ParseKeySpan(out bool hasEscape)
        {
            var s = _src;
            int p = _pos;
            if (p >= s.Length || s[p] != '"') throw new FormatException("Expected key");
            p++;
            int start = p;
            int len = s.Length;
            while (p < len)
            {
                char c = s[p];
                if (c == '"')
                {
                    hasEscape = false;
                    _pos = p + 1;
                    return s.Slice(start, p - start);
                }
                if (c == '\\')
                {
                    hasEscape = true;
                    return ReadOnlySpan<char>.Empty;
                }
                p++;
            }
            throw new FormatException("Unterminated key");
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private double ParseNumber()
        {
            var s = _src;
            int p = _pos;
            int len = s.Length;
            int start = p;
            bool neg = false;
            if (p < len && s[p] == '-') { neg = true; p++; }
            if (p >= len) throw new FormatException("Invalid number");

            // Fast integer path
            if (s[p] >= '0' && s[p] <= '9')
            {
                int intAcc = 0;
                int digits = 0;
                if (s[p] == '0')
                {
                    p++;
                    digits = 1;
                }
                else
                {
                    while (p < len)
                    {
                        char c = s[p];
                        if (c < '0' || c > '9') break;
                        if (digits < 9) intAcc = intAcc * 10 + (c - '0');
                        digits++;
                        p++;
                    }
                }
                if (digits <= 9 && (p >= len || (s[p] != '.' && s[p] != 'e' && s[p] != 'E')))
                {
                    _pos = p;
                    return neg ? -intAcc : intAcc;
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
                _pos = p;
                double d = double.Parse(s.Slice(start, p - start), NumberStyles.Float, CultureInfo.InvariantCulture);
                if (!double.IsFinite(d)) throw new FormatException("Non-finite number");
                return d;
            }
            throw new FormatException("Invalid number");
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private bool TryParseInt32Fast(out int val)
        {
            var s = _src;
            int p = _pos;
            int len = s.Length;
            if (p >= len) { val = 0; return false; }
            bool neg = false;
            if (s[p] == '-') { neg = true; p++; }
            if (p >= len || s[p] < '0' || s[p] > '9') { val = 0; return false; }
            int acc = 0;
            int digits = 0;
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
                _pos = p;
                val = neg ? -acc : acc;
                return true;
            }
            double d = ParseNumber();
            if (Math.Floor(d) == d && d >= -2147483648.0 && d <= 2147483647.0)
            {
                val = (int)d;
                return true;
            }
            val = 0;
            return false;
        }

        public ImpNode ParseDocument()
        {
            SkipWs();
            ImpNode n = ParseValue();
            SkipWs();
            if (_pos != _src.Length) throw new FormatException("Trailing JSON");
            return n;
        }

        private ImpNode ParseValue()
        {
            SkipWs();
            if (_pos >= _src.Length) throw new FormatException("Unexpected EOF");
            char c = _src[_pos];
            if (c == '"') return new ImpNode { Kind = ImpKind.String, StrVal = ParseString() };
            if (c == '{') return ParseObject();
            if (c == '[') return ParseArray();
            if (c == '-' || (c >= '0' && c <= '9')) return new ImpNode { Kind = ImpKind.Number, NumVal = ParseNumber() };
            if (c == 't')
            {
                if (_pos + 4 > _src.Length || !_src.Slice(_pos, 4).SequenceEqual("true".AsSpan())) throw new FormatException("Expected true");
                _pos += 4;
                return new ImpNode { Kind = ImpKind.Bool, BoolVal = true };
            }
            if (c == 'f')
            {
                if (_pos + 5 > _src.Length || !_src.Slice(_pos, 5).SequenceEqual("false".AsSpan())) throw new FormatException("Expected false");
                _pos += 5;
                return new ImpNode { Kind = ImpKind.Bool, BoolVal = false };
            }
            if (c == 'n')
            {
                if (_pos + 4 > _src.Length || !_src.Slice(_pos, 4).SequenceEqual("null".AsSpan())) throw new FormatException("Expected null");
                _pos += 4;
                return new ImpNode { Kind = ImpKind.Null };
            }
            throw new FormatException("Unexpected char");
        }

        private ImpNode ParseArray()
        {
            _pos++;
            SkipWs();
            if (_pos < _src.Length && _src[_pos] == ']')
            {
                _pos++;
                return new ImpNode { Kind = ImpKind.Array, ArrVal = Array.Empty<ImpNode>() };
            }
            var list = new List<ImpNode>(8);
            while (true)
            {
                list.Add(ParseValue());
                SkipWs();
                if (_pos >= _src.Length) throw new FormatException("Unterminated array");
                if (_src[_pos] == ',') _pos++;
                else if (_src[_pos] == ']') { _pos++; return new ImpNode { Kind = ImpKind.Array, ArrVal = list.ToArray() }; }
                else throw new FormatException("Expected ',' or ']'");
            }
        }

        private ImpNode ParseObject()
        {
            _pos++;
            SkipWs();
            if (_pos < _src.Length && _src[_pos] == '}')
            {
                _pos++;
                return new ImpNode { Kind = ImpKind.Object, ObjVal = Array.Empty<ImpProp>() };
            }
            var list = new List<ImpProp>(8);
            while (true)
            {
                SkipWs();
                string key = ParseString();
                SkipWs();
                if (_pos >= _src.Length || _src[_pos] != ':') throw new FormatException("Expected ':'");
                _pos++;
                ImpNode val = ParseValue();
                list.Add(new ImpProp { Key = key, Value = val });
                SkipWs();
                if (_pos >= _src.Length) throw new FormatException("Unterminated object");
                if (_src[_pos] == ',') _pos++;
                else if (_src[_pos] == '}') { _pos++; return new ImpNode { Kind = ImpKind.Object, ObjVal = list.ToArray() }; }
                else throw new FormatException("Expected ',' or '}'");
            }
        }

        private void SkipValue()
        {
            SkipWs();
            if (_pos >= _src.Length) throw new FormatException("EOF");
            char c = _src[_pos];
            if (c == '"') { ParseString(); return; }
            if (c == '{')
            {
                _pos++; SkipWs();
                if (_pos < _src.Length && _src[_pos] == '}') { _pos++; return; }
                while (true)
                {
                    SkipWs(); ParseString(); SkipWs();
                    if (_pos >= _src.Length || _src[_pos] != ':') throw new FormatException(":");
                    _pos++; SkipValue(); SkipWs();
                    if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                    if (_pos < _src.Length && _src[_pos] == '}') { _pos++; return; }
                    throw new FormatException("}");
                }
            }
            if (c == '[')
            {
                _pos++; SkipWs();
                if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return; }
                while (true)
                {
                    SkipValue(); SkipWs();
                    if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                    if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return; }
                    throw new FormatException("]");
                }
            }
            if (c == 't') { _pos += 4; return; }
            if (c == 'f') { _pos += 5; return; }
            if (c == 'n') { _pos += 4; return; }
            ParseNumber();
        }

        // Direct single-pass streaming decoder (combined fast path; returns null to trigger exact Argonaut error path)
        public PayloadImp? TryDecodePayloadDirect()
        {
            SkipWs();
            if (_pos >= _src.Length || _src[_pos] != '{') return null;
            _pos++;
            SkipWs();
            bool hasVersion = false, hasUsers = false, hasEvents = false;
            int version = 0;
            string? next = null;
            List<UserImp>? users = null;
            List<EventImp>? events = null;

            if (_pos < _src.Length && _src[_pos] == '}')
            {
                _pos++;
                return null;
            }
            while (true)
            {
                SkipWs();
                var key = ParseKeySpan(out bool esc);
                if (esc) return null;
                SkipWs();
                if (_pos >= _src.Length || _src[_pos] != ':') return null;
                _pos++;
                SkipWs();

                if (key.SequenceEqual("version".AsSpan()))
                {
                    if (!TryParseInt32Fast(out version)) return null;
                    hasVersion = true;
                }
                else if (key.SequenceEqual("next".AsSpan()))
                {
                    if (_pos < _src.Length && _src[_pos] == 'n')
                    {
                        if (_pos + 4 > _src.Length || !_src.Slice(_pos, 4).SequenceEqual("null".AsSpan())) return null;
                        _pos += 4;
                        next = null;
                    }
                    else if (_pos < _src.Length && _src[_pos] == '"')
                    {
                        next = ParseString();
                    }
                    else return null;
                }
                else if (key.SequenceEqual("users".AsSpan()))
                {
                    users = TryDecodeUsersDirect();
                    if (users is null) return null;
                    hasUsers = true;
                }
                else if (key.SequenceEqual("events".AsSpan()))
                {
                    events = TryDecodeEventsDirect();
                    if (events is null) return null;
                    hasEvents = true;
                }
                else
                {
                    SkipValue();
                }

                SkipWs();
                if (_pos >= _src.Length) return null;
                if (_src[_pos] == ',') _pos++;
                else if (_src[_pos] == '}') { _pos++; break; }
                else return null;
            }
            SkipWs();
            if (_pos != _src.Length || !hasVersion || !hasUsers || !hasEvents) return null;
            return new PayloadImp { Version = version, Next = next, Users = users!, Events = events! };
        }

        private List<UserImp>? TryDecodeUsersDirect()
        {
            if (_pos >= _src.Length || _src[_pos] != '[') return null;
            _pos++;
            SkipWs();
            var list = new List<UserImp>();
            if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return list; }
            while (true)
            {
                SkipWs();
                if (_pos >= _src.Length || _src[_pos] != '{') return null;
                _pos++;
                SkipWs();
                bool hasId = false, hasName = false, hasActive = false, hasTags = false;
                var u = new UserImp();
                if (_pos < _src.Length && _src[_pos] == '}') return null;
                while (true)
                {
                    SkipWs();
                    var key = ParseKeySpan(out bool esc);
                    if (esc) return null;
                    SkipWs();
                    if (_pos >= _src.Length || _src[_pos] != ':') return null;
                    _pos++;
                    SkipWs();

                    if (key.SequenceEqual("id".AsSpan()))
                    {
                        if (!TryParseInt32Fast(out u.Id)) return null;
                        hasId = true;
                    }
                    else if (key.SequenceEqual("name".AsSpan()))
                    {
                        if (_pos >= _src.Length || _src[_pos] != '"') return null;
                        u.Name = ParseString();
                        hasName = true;
                    }
                    else if (key.SequenceEqual("active".AsSpan()))
                    {
                        if (_pos + 4 <= _src.Length && _src.Slice(_pos, 4).SequenceEqual("true".AsSpan()))
                        {
                            _pos += 4; u.Active = true; hasActive = true;
                        }
                        else if (_pos + 5 <= _src.Length && _src.Slice(_pos, 5).SequenceEqual("false".AsSpan()))
                        {
                            _pos += 5; u.Active = false; hasActive = true;
                        }
                        else return null;
                    }
                    else if (key.SequenceEqual("profile".AsSpan()))
                    {
                        if (_pos + 4 <= _src.Length && _src.Slice(_pos, 4).SequenceEqual("null".AsSpan()))
                        {
                            _pos += 4; u.Profile = null;
                        }
                        else
                        {
                            var pr = TryDecodeProfileDirect();
                            if (pr is null) return null;
                            u.Profile = pr;
                        }
                    }
                    else if (key.SequenceEqual("tags".AsSpan()))
                    {
                        if (_pos >= _src.Length || _src[_pos] != '[') return null;
                        _pos++;
                        SkipWs();
                        var tags = new List<string>();
                        if (_pos < _src.Length && _src[_pos] == ']') { _pos++; }
                        else
                        {
                            while (true)
                            {
                                SkipWs();
                                if (_pos >= _src.Length || _src[_pos] != '"') return null;
                                tags.Add(ParseString());
                                SkipWs();
                                if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                                if (_pos < _src.Length && _src[_pos] == ']') { _pos++; break; }
                                return null;
                            }
                        }
                        u.Tags = tags;
                        hasTags = true;
                    }
                    else
                    {
                        SkipValue();
                    }

                    SkipWs();
                    if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                    if (_pos < _src.Length && _src[_pos] == '}') { _pos++; break; }
                    return null;
                }
                if (!hasId || !hasName || !hasActive || !hasTags) return null;
                list.Add(u);
                SkipWs();
                if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return list; }
                return null;
            }
        }

        private ProfileImp? TryDecodeProfileDirect()
        {
            if (_pos >= _src.Length || _src[_pos] != '{') return null;
            _pos++;
            SkipWs();
            bool hasCity = false, hasScores = false;
            var p = new ProfileImp();
            if (_pos < _src.Length && _src[_pos] == '}') return null;
            while (true)
            {
                SkipWs();
                var key = ParseKeySpan(out bool esc);
                if (esc) return null;
                SkipWs();
                if (_pos >= _src.Length || _src[_pos] != ':') return null;
                _pos++;
                SkipWs();

                if (key.SequenceEqual("city".AsSpan()))
                {
                    if (_pos >= _src.Length || _src[_pos] != '"') return null;
                    p.City = ParseString();
                    hasCity = true;
                }
                else if (key.SequenceEqual("note".AsSpan()))
                {
                    if (_pos + 4 <= _src.Length && _src.Slice(_pos, 4).SequenceEqual("null".AsSpan()))
                    {
                        _pos += 4; p.Note = null;
                    }
                    else if (_pos < _src.Length && _src[_pos] == '"')
                    {
                        p.Note = ParseString();
                    }
                    else return null;
                }
                else if (key.SequenceEqual("scores".AsSpan()))
                {
                    if (_pos >= _src.Length || _src[_pos] != '[') return null;
                    _pos++;
                    SkipWs();
                    var scores = new List<double>();
                    if (_pos < _src.Length && _src[_pos] == ']') { _pos++; }
                    else
                    {
                        while (true)
                        {
                            SkipWs();
                            if (_pos >= _src.Length) return null;
                            char nc = _src[_pos];
                            if (nc != '-' && (nc < '0' || nc > '9')) return null;
                            scores.Add(ParseNumber());
                            SkipWs();
                            if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                            if (_pos < _src.Length && _src[_pos] == ']') { _pos++; break; }
                            return null;
                        }
                    }
                    p.Scores = scores;
                    hasScores = true;
                }
                else
                {
                    SkipValue();
                }

                SkipWs();
                if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                if (_pos < _src.Length && _src[_pos] == '}') { _pos++; break; }
                return null;
            }
            return (hasCity && hasScores) ? p : null;
        }

        private List<EventImp>? TryDecodeEventsDirect()
        {
            if (_pos >= _src.Length || _src[_pos] != '[') return null;
            _pos++;
            SkipWs();
            var list = new List<EventImp>();
            if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return list; }
            while (true)
            {
                SkipWs();
                if (_pos >= _src.Length || _src[_pos] != '{') return null;
                _pos++;
                SkipWs();
                string? tag = null;
                string? path = null;
                int? duration = null;
                bool hasOrderId = false;
                int orderId = 0;
                List<ItemImp>? items = null;

                if (_pos < _src.Length && _src[_pos] == '}') return null;
                while (true)
                {
                    SkipWs();
                    var key = ParseKeySpan(out bool esc);
                    if (esc) return null;
                    SkipWs();
                    if (_pos >= _src.Length || _src[_pos] != ':') return null;
                    _pos++;
                    SkipWs();

                    if (key.SequenceEqual("tag".AsSpan()))
                    {
                        if (_pos >= _src.Length || _src[_pos] != '"') return null;
                        tag = ParseString();
                    }
                    else if (key.SequenceEqual("path".AsSpan()))
                    {
                        if (_pos >= _src.Length || _src[_pos] != '"') return null;
                        path = ParseString();
                    }
                    else if (key.SequenceEqual("duration".AsSpan()))
                    {
                        if (_pos + 4 <= _src.Length && _src.Slice(_pos, 4).SequenceEqual("null".AsSpan()))
                        {
                            _pos += 4; duration = null;
                        }
                        else
                        {
                            if (!TryParseInt32Fast(out int d)) return null;
                            duration = d;
                        }
                    }
                    else if (key.SequenceEqual("orderId".AsSpan()))
                    {
                        if (!TryParseInt32Fast(out orderId)) return null;
                        hasOrderId = true;
                    }
                    else if (key.SequenceEqual("items".AsSpan()))
                    {
                        items = TryDecodeItemsDirect();
                        if (items is null) return null;
                    }
                    else
                    {
                        SkipValue();
                    }

                    SkipWs();
                    if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                    if (_pos < _src.Length && _src[_pos] == '}') { _pos++; break; }
                    return null;
                }

                if (tag == "view" && path is not null)
                {
                    list.Add(new EventImp { IsPurchase = false, Path = path, Duration = duration });
                }
                else if (tag == "purchase" && hasOrderId && items is not null)
                {
                    list.Add(new EventImp { IsPurchase = true, OrderId = orderId, Items = items });
                }
                else return null;

                SkipWs();
                if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return list; }
                return null;
            }
        }

        private List<ItemImp>? TryDecodeItemsDirect()
        {
            if (_pos >= _src.Length || _src[_pos] != '[') return null;
            _pos++;
            SkipWs();
            var list = new List<ItemImp>();
            if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return list; }
            while (true)
            {
                SkipWs();
                if (_pos >= _src.Length || _src[_pos] != '{') return null;
                _pos++;
                SkipWs();
                bool hasSku = false, hasQty = false, hasPrice = false;
                var it = new ItemImp();
                if (_pos < _src.Length && _src[_pos] == '}') return null;
                while (true)
                {
                    SkipWs();
                    var key = ParseKeySpan(out bool esc);
                    if (esc) return null;
                    SkipWs();
                    if (_pos >= _src.Length || _src[_pos] != ':') return null;
                    _pos++;
                    SkipWs();

                    if (key.SequenceEqual("sku".AsSpan()))
                    {
                        if (_pos >= _src.Length || _src[_pos] != '"') return null;
                        it.Sku = ParseString();
                        hasSku = true;
                    }
                    else if (key.SequenceEqual("quantity".AsSpan()))
                    {
                        if (!TryParseInt32Fast(out it.Quantity)) return null;
                        hasQty = true;
                    }
                    else if (key.SequenceEqual("price".AsSpan()))
                    {
                        if (_pos >= _src.Length) return null;
                        char nc = _src[_pos];
                        if (nc != '-' && (nc < '0' || nc > '9')) return null;
                        it.Price = ParseNumber();
                        hasPrice = true;
                    }
                    else
                    {
                        SkipValue();
                    }

                    SkipWs();
                    if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                    if (_pos < _src.Length && _src[_pos] == '}') { _pos++; break; }
                    return null;
                }
                if (!hasSku || !hasQty || !hasPrice) return null;
                list.Add(it);
                SkipWs();
                if (_pos < _src.Length && _src[_pos] == ',') { _pos++; continue; }
                if (_pos < _src.Length && _src[_pos] == ']') { _pos++; return list; }
                return null;
            }
        }
    }

    private static ImpNode ParseImp(string text) => new ImpParser(text).ParseDocument();

    private static string CanonicalHashImpNode(ImpNode node)
    {
        var sb = new StringBuilder(256);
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
                for (int i = 0; i < arr.Length; i++)
                {
                    if (i > 0) sb.Append(',');
                    WriteCanonicalImpNode(arr[i], sb);
                }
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
                for (int i = 0; i < keys.Count; i++)
                {
                    if (i > 0) sb.Append(',');
                    WriteJsonString(keys[i], sb);
                    sb.Append(':');
                    WriteCanonicalImpNode(dedup[keys[i]], sb);
                }
                sb.Append('}');
                break;
            }
        }
    }

    private static bool TryGetImpInt(ImpNode node, out int val, out DecodeErr? err)
    {
        if (node.Kind != ImpKind.Number || !double.IsFinite(node.NumVal))
        {
            val = 0;
            err = new ErrTypeMismatch("Number");
            return false;
        }
        double d = node.NumVal;
        if (Math.Floor(d) != d || d < -2147483648.0 || d > 2147483647.0)
        {
            val = 0;
            err = new ErrTypeMismatch("Integer");
            return false;
        }
        val = (int)d;
        err = null;
        return true;
    }

    private static ImpResult DecodePayloadImp(ImpNode root)
    {
        if (root.Kind != ImpKind.Object)
        {
            return new ImpResult { Error = new ErrTypeMismatch("Object") };
        }
        var rootProps = root.ObjVal!;
        int evPos = -1, nextPos = -1, usersPos = -1, verPos = -1;
        for (int i = 0; i < rootProps.Length; i++)
        {
            string k = rootProps[i].Key;
            if (k == "events") evPos = i;
            else if (k == "next") nextPos = i;
            else if (k == "users") usersPos = i;
            else if (k == "version") verPos = i;
        }

        // Alphabetical field order: events, next, users, version
        if (evPos < 0) return new ImpResult { Error = new ErrAtKey("events", ErrMissingValue.Instance) };
        var evNode = rootProps[evPos].Value;
        if (evNode.Kind != ImpKind.Array) return new ImpResult { Error = new ErrAtKey("events", new ErrTypeMismatch("Array")) };
        var rawEvents = evNode.ArrVal!;
        var events = new List<EventImp>(rawEvents.Length);
        for (int ei = 0; ei < rawEvents.Length; ei++)
        {
            var eNode = rawEvents[ei];
            if (eNode.Kind != ImpKind.Object)
                return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrTypeMismatch("Object")))) };
            var ep = eNode.ObjVal!;
            int tagP = -1, pathP = -1, durP = -1, oidP = -1, itemsP = -1;
            for (int j = 0; j < ep.Length; j++)
            {
                string k = ep[j].Key;
                if (k == "tag") tagP = j;
                else if (k == "path") pathP = j;
                else if (k == "duration") durP = j;
                else if (k == "orderId") oidP = j;
                else if (k == "items") itemsP = j;
            }
            if (tagP < 0)
                return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("tag", ErrMissingValue.Instance)))) };
            if (ep[tagP].Value.Kind != ImpKind.String)
                return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("tag", new ErrTypeMismatch("String"))))) };
            string tag = ep[tagP].Value.StrVal!;
            if (tag == "view")
            {
                if (pathP < 0)
                    return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("path", ErrMissingValue.Instance)))) };
                if (ep[pathP].Value.Kind != ImpKind.String)
                    return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("path", new ErrTypeMismatch("String"))))) };
                int? duration = null;
                if (durP >= 0 && ep[durP].Value.Kind != ImpKind.Null)
                {
                    if (!TryGetImpInt(ep[durP].Value, out int dVal, out var dErr))
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("duration", dErr!)))) };
                    duration = dVal;
                }
                events.Add(new EventImp { IsPurchase = false, Path = ep[pathP].Value.StrVal!, Duration = duration });
            }
            else if (tag == "purchase")
            {
                if (oidP < 0)
                    return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("orderId", ErrMissingValue.Instance)))) };
                if (!TryGetImpInt(ep[oidP].Value, out int oid, out var oidErr))
                    return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("orderId", oidErr!)))) };
                if (itemsP < 0)
                    return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", ErrMissingValue.Instance)))) };
                if (ep[itemsP].Value.Kind != ImpKind.Array)
                    return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrTypeMismatch("Array"))))) };
                var rawItems = ep[itemsP].Value.ArrVal!;
                var items = new List<ItemImp>(rawItems.Length);
                for (int ii = 0; ii < rawItems.Length; ii++)
                {
                    var itNode = rawItems[ii];
                    if (itNode.Kind != ImpKind.Object)
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrNamed("Array", new ErrAtIndex(ii, new ErrTypeMismatch("Object"))))))) };
                    var ip = itNode.ObjVal!;
                    int prP = -1, qtyP = -1, skuP = -1;
                    for (int m = 0; m < ip.Length; m++)
                    {
                        string k = ip[m].Key;
                        if (k == "price") prP = m;
                        else if (k == "quantity") qtyP = m;
                        else if (k == "sku") skuP = m;
                    }
                    if (prP < 0)
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrNamed("Array", new ErrAtIndex(ii, new ErrAtKey("price", ErrMissingValue.Instance))))))) };
                    if (ip[prP].Value.Kind != ImpKind.Number)
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrNamed("Array", new ErrAtIndex(ii, new ErrAtKey("price", new ErrTypeMismatch("Number")))))))) };
                    if (qtyP < 0)
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrNamed("Array", new ErrAtIndex(ii, new ErrAtKey("quantity", ErrMissingValue.Instance))))))) };
                    if (!TryGetImpInt(ip[qtyP].Value, out int qty, out var qtyErr))
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrNamed("Array", new ErrAtIndex(ii, new ErrAtKey("quantity", qtyErr!))))))) };
                    if (skuP < 0)
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrNamed("Array", new ErrAtIndex(ii, new ErrAtKey("sku", ErrMissingValue.Instance))))))) };
                    if (ip[skuP].Value.Kind != ImpKind.String)
                        return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrAtKey("items", new ErrNamed("Array", new ErrAtIndex(ii, new ErrAtKey("sku", new ErrTypeMismatch("String")))))))) };
                    items.Add(new ItemImp { Price = ip[prP].Value.NumVal, Quantity = qty, Sku = ip[skuP].Value.StrVal! });
                }
                events.Add(new EventImp { IsPurchase = true, OrderId = oid, Items = items });
            }
            else
            {
                return new ImpResult { Error = new ErrAtKey("events", new ErrNamed("Array", new ErrAtIndex(ei, new ErrTypeMismatch("Event tag")))) };
            }
        }

        string? next = null;
        if (nextPos >= 0 && rootProps[nextPos].Value.Kind != ImpKind.Null)
        {
            if (rootProps[nextPos].Value.Kind != ImpKind.String)
                return new ImpResult { Error = new ErrAtKey("next", new ErrTypeMismatch("String")) };
            next = rootProps[nextPos].Value.StrVal!;
        }

        if (usersPos < 0) return new ImpResult { Error = new ErrAtKey("users", ErrMissingValue.Instance) };
        var uArrNode = rootProps[usersPos].Value;
        if (uArrNode.Kind != ImpKind.Array) return new ImpResult { Error = new ErrAtKey("users", new ErrTypeMismatch("Array")) };
        var rawUsers = uArrNode.ArrVal!;
        var users = new List<UserImp>(rawUsers.Length);
        for (int ui = 0; ui < rawUsers.Length; ui++)
        {
            var uNode = rawUsers[ui];
            if (uNode.Kind != ImpKind.Object)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrTypeMismatch("Object")))) };
            var up = uNode.ObjVal!;
            int actP = -1, idP = -1, nameP = -1, profP = -1, tagsP = -1;
            for (int j = 0; j < up.Length; j++)
            {
                string k = up[j].Key;
                if (k == "active") actP = j;
                else if (k == "id") idP = j;
                else if (k == "name") nameP = j;
                else if (k == "profile") profP = j;
                else if (k == "tags") tagsP = j;
            }
            if (actP < 0)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("active", ErrMissingValue.Instance)))) };
            if (up[actP].Value.Kind != ImpKind.Bool)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("active", new ErrTypeMismatch("Boolean"))))) };
            if (idP < 0)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("id", ErrMissingValue.Instance)))) };
            if (!TryGetImpInt(up[idP].Value, out int uid, out var uidErr))
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("id", uidErr!)))) };
            if (nameP < 0)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("name", ErrMissingValue.Instance)))) };
            if (up[nameP].Value.Kind != ImpKind.String)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("name", new ErrTypeMismatch("String"))))) };

            ProfileImp? profile = null;
            if (profP >= 0 && up[profP].Value.Kind != ImpKind.Null)
            {
                var pNode = up[profP].Value;
                if (pNode.Kind != ImpKind.Object)
                    return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("profile", new ErrTypeMismatch("Object"))))) };
                var pp = pNode.ObjVal!;
                int cityP = -1, noteP = -1, scP = -1;
                for (int m = 0; m < pp.Length; m++)
                {
                    string k = pp[m].Key;
                    if (k == "city") cityP = m;
                    else if (k == "note") noteP = m;
                    else if (k == "scores") scP = m;
                }
                if (cityP < 0)
                    return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("profile", new ErrAtKey("city", ErrMissingValue.Instance))))) };
                if (pp[cityP].Value.Kind != ImpKind.String)
                    return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("profile", new ErrAtKey("city", new ErrTypeMismatch("String")))))) };
                string? note = null;
                if (noteP >= 0 && pp[noteP].Value.Kind != ImpKind.Null)
                {
                    if (pp[noteP].Value.Kind != ImpKind.String)
                        return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("profile", new ErrAtKey("note", new ErrTypeMismatch("String")))))) };
                    note = pp[noteP].Value.StrVal!;
                }
                if (scP < 0)
                    return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("profile", new ErrAtKey("scores", ErrMissingValue.Instance))))) };
                if (pp[scP].Value.Kind != ImpKind.Array)
                    return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("profile", new ErrAtKey("scores", new ErrTypeMismatch("Array")))))) };
                var rawSc = pp[scP].Value.ArrVal!;
                var scores = new List<double>(rawSc.Length);
                for (int si = 0; si < rawSc.Length; si++)
                {
                    if (rawSc[si].Kind != ImpKind.Number)
                        return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("profile", new ErrAtKey("scores", new ErrNamed("Array", new ErrAtIndex(si, new ErrTypeMismatch("Number")))))))) };
                    scores.Add(rawSc[si].NumVal);
                }
                profile = new ProfileImp { City = pp[cityP].Value.StrVal!, Note = note, Scores = scores };
            }

            if (tagsP < 0)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("tags", ErrMissingValue.Instance)))) };
            if (up[tagsP].Value.Kind != ImpKind.Array)
                return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("tags", new ErrTypeMismatch("Array"))))) };
            var rawTags = up[tagsP].Value.ArrVal!;
            var tags = new List<string>(rawTags.Length);
            for (int ti = 0; ti < rawTags.Length; ti++)
            {
                if (rawTags[ti].Kind != ImpKind.String)
                    return new ImpResult { Error = new ErrAtKey("users", new ErrNamed("Array", new ErrAtIndex(ui, new ErrAtKey("tags", new ErrNamed("Array", new ErrAtIndex(ti, new ErrTypeMismatch("String"))))))) };
                tags.Add(rawTags[ti].StrVal!);
            }

            users.Add(new UserImp { Id = uid, Name = up[nameP].Value.StrVal!, Active = up[actP].Value.BoolVal, Profile = profile, Tags = tags });
        }

        if (verPos < 0) return new ImpResult { Error = new ErrAtKey("version", ErrMissingValue.Instance) };
        if (!TryGetImpInt(rootProps[verPos].Value, out int version, out var verErr))
            return new ImpResult { Error = new ErrAtKey("version", verErr!) };

        return new ImpResult { Payload = new PayloadImp { Version = version, Next = next, Users = users, Events = events } };
    }

    private static ImpResult DecodeTextImp(string text)
    {
        var parser = new ImpParser(text);
        var fast = parser.TryDecodePayloadDirect();
        if (fast is not null)
        {
            return new ImpResult { Payload = fast };
        }
        return DecodePayloadImp(ParseImp(text));
    }

    private static string FingerprintImp(ImpResult res)
    {
        var sb = new StringBuilder(512);
        if (res.Error is not null)
        {
            sb.Append("{\"error\":");
            WriteJsonString(PrintDecodeError(res.Error), sb);
            sb.Append('}');
            return Sha256Hex(sb.ToString());
        }
        var p = res.Payload!;
        sb.Append("{\"value\":{\"events\":[");
        for (int i = 0; i < p.Events.Count; i++)
        {
            if (i > 0) sb.Append(',');
            var ev = p.Events[i];
            if (!ev.IsPurchase)
            {
                sb.Append("{\"duration\":");
                if (ev.Duration.HasValue) sb.Append(ev.Duration.Value.ToString(CultureInfo.InvariantCulture));
                else sb.Append("null");
                sb.Append(",\"path\":");
                WriteJsonString(ev.Path, sb);
                sb.Append(",\"tag\":\"view\"}");
            }
            else
            {
                sb.Append("{\"items\":[");
                var items = ev.Items!;
                for (int j = 0; j < items.Count; j++)
                {
                    if (j > 0) sb.Append(',');
                    var it = items[j];
                    sb.Append("{\"price\":");
                    WriteJsNumber(it.Price, sb);
                    sb.Append(",\"quantity\":");
                    sb.Append(it.Quantity.ToString(CultureInfo.InvariantCulture));
                    sb.Append(",\"sku\":");
                    WriteJsonString(it.Sku, sb);
                    sb.Append('}');
                }
                sb.Append("],\"orderId\":");
                sb.Append(ev.OrderId.ToString(CultureInfo.InvariantCulture));
                sb.Append(",\"tag\":\"purchase\"}");
            }
        }
        sb.Append("],\"next\":");
        if (p.Next is not null) WriteJsonString(p.Next, sb);
        else sb.Append("null");
        sb.Append(",\"users\":[");
        for (int i = 0; i < p.Users.Count; i++)
        {
            if (i > 0) sb.Append(',');
            var u = p.Users[i];
            sb.Append("{\"active\":");
            sb.Append(u.Active ? "true" : "false");
            sb.Append(",\"id\":");
            sb.Append(u.Id.ToString(CultureInfo.InvariantCulture));
            sb.Append(",\"name\":");
            WriteJsonString(u.Name, sb);
            sb.Append(",\"profile\":");
            if (u.Profile is null)
            {
                sb.Append("null");
            }
            else
            {
                sb.Append("{\"city\":");
                WriteJsonString(u.Profile.City, sb);
                sb.Append(",\"note\":");
                if (u.Profile.Note is not null) WriteJsonString(u.Profile.Note, sb);
                else sb.Append("null");
                sb.Append(",\"scores\":[");
                for (int j = 0; j < u.Profile.Scores.Count; j++)
                {
                    if (j > 0) sb.Append(',');
                    WriteJsNumber(u.Profile.Scores[j], sb);
                }
                sb.Append("]}");
            }
            sb.Append(",\"tags\":[");
            for (int j = 0; j < u.Tags.Count; j++)
            {
                if (j > 0) sb.Append(',');
                WriteJsonString(u.Tags[j], sb);
            }
            sb.Append("]}");
        }
        sb.Append("],\"version\":");
        sb.Append(p.Version.ToString(CultureInfo.InvariantCulture));
        sb.Append("}}");
        return Sha256Hex(sb.ToString());
    }

    // -------------------------------------------------------------------------
    // Corpus discovery + harness (matching JsonDecoding.cs / py_dec.py)
    // -------------------------------------------------------------------------
    private static string ResolveCorpusPath()
    {
        string? envPath = Environment.GetEnvironmentVariable("DIAG_CORPUS");
        if (!string.IsNullOrEmpty(envPath)) return envPath;
        string rel = Path.Combine("test", "fixtures", "json-decoding", "corpus.json");
        string? dir = Environment.CurrentDirectory;
        while (!string.IsNullOrEmpty(dir))
        {
            string candidate = Path.Combine(dir, rel);
            if (File.Exists(candidate)) return candidate;
            dir = Path.GetDirectoryName(dir);
        }
        throw new FileNotFoundException("Could not locate test/fixtures/json-decoding/corpus.json (set DIAG_CORPUS).");
    }

    private static string[] PhaseList()
    {
        string? requested = Environment.GetEnvironmentVariable("DIAG_PHASES");
        if (string.IsNullOrEmpty(requested)) return new[] { "parse", "decode", "combined" };
        string[] parts = requested.Split(',');
        for (int i = 0; i < parts.Length; i++) parts[i] = parts[i].Trim();
        return parts;
    }

    public static int Main(string[] args)
    {
        string mode = args.Length > 0 ? args[0] : "ffi";
        if (mode != "ffi" && mode != "fficc")
        {
            Console.Error.WriteLine("Usage: CsDec <ffi|fficc>");
            return 1;
        }

        string corpusPath = ResolveCorpusPath();
        string rawCorpus = File.ReadAllText(corpusPath, Encoding.UTF8);

        var names = new List<string>();
        var contents = new List<string>();
        var benchmarks = new List<bool>();
        using (var doc = JsonDocument.Parse(rawCorpus))
        {
            foreach (var item in doc.RootElement.EnumerateArray())
            {
                names.Add(item.GetProperty("name").GetString() ?? string.Empty);
                contents.Add(item.GetProperty("contents").GetString() ?? string.Empty);
                benchmarks.Add(item.TryGetProperty("benchmark", out var bm) && bm.ValueKind == JsonValueKind.True);
            }
        }

        int n = names.Count;
        var expectedJson = new string[n];
        var expectedAst = new string[n];
        var indices = new List<int>();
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
                    throw new InvalidOperationException($"FP parse hash mismatch at {names[i]}");
                }
                expectedAst[i] = FingerprintFp(DecodePayloadFp(p));
            }
            else
            {
                var p = ParseImp(contents[i]);
                parsedImp![i] = p;
                if (CanonicalHashImpNode(p) != expectedJson[i])
                {
                    throw new InvalidOperationException($"Imp parse hash mismatch at {names[i]}");
                }
                string hDec = FingerprintImp(DecodePayloadImp(p));
                string hComb = FingerprintImp(DecodeTextImp(contents[i]));
                if (hDec != hComb)
                {
                    throw new InvalidOperationException($"Imp decode vs combined mismatch at {names[i]}");
                }
                expectedAst[i] = hDec;
            }
            if (benchmarks[i]) indices.Add(i);
        }

        if (indices.Count == 0) throw new InvalidOperationException("No timed cases");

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
                    throw new InvalidOperationException($"JSON fingerprint mismatch at {names[i]}: got {expectedJson[i]}, want {wantJson}");
                }
                if (expectedAst[i] != wantAst)
                {
                    throw new InvalidOperationException($"AST fingerprint mismatch at {names[i]}: got {expectedAst[i]}, want {wantAst}");
                }
            }
        }

        string[] phases = PhaseList();
        var phaseSamples = new Dictionary<string, List<(double TimeUs, long AllocBytes)>>();
        var phaseBest = new Dictionary<string, double>();

        foreach (string phase in phases)
        {
            if (phase != "parse" && phase != "decode" && phase != "combined")
            {
                throw new InvalidOperationException("unknown phase " + phase);
            }

            var samples = new List<(double, long)>();
            double best = double.MaxValue;

            for (int pass = 0; pass < 7; pass++)
            {
                var results = new object[indices.Count];
                long allocBefore = GC.GetTotalAllocatedBytes(true);
                long start = Stopwatch.GetTimestamp();
                for (int slot = 0; slot < indices.Count; slot++)
                {
                    int idx = indices[slot];
                    object res;
                    if (mode == "ffi")
                    {
                        res = phase switch
                        {
                            "parse" => ParseFp(contents[idx]),
                            "decode" => DecodePayloadFp(parsedFp![idx]),
                            "combined" => DecodeTextFp(contents[idx]),
                            _ => throw new InvalidOperationException("unknown phase " + phase),
                        };
                    }
                    else
                    {
                        res = phase switch
                        {
                            "parse" => ParseImp(contents[idx]),
                            "decode" => DecodePayloadImp(parsedImp![idx]),
                            "combined" => DecodeTextImp(contents[idx]),
                            _ => throw new InvalidOperationException("unknown phase " + phase),
                        };
                    }
                    results[slot] = res;
                    Volatile.Write(ref _sink, res);
                }
                double elapsed = (Stopwatch.GetTimestamp() - start) * TicksToMicros;
                long allocAfter = GC.GetTotalAllocatedBytes(true);

                for (int slot = 0; slot < indices.Count; slot++)
                {
                    int idx = indices[slot];
                    string actual;
                    string expected = phase == "parse" ? expectedJson[idx] : expectedAst[idx];
                    if (mode == "ffi")
                    {
                        actual = phase == "parse"
                            ? CanonicalHashJsonVal((JsonVal)results[slot])
                            : FingerprintFp((Either<PayloadFp>)results[slot]);
                    }
                    else
                    {
                        actual = phase == "parse"
                            ? CanonicalHashImpNode((ImpNode)results[slot])
                            : FingerprintImp((ImpResult)results[slot]);
                    }
                    if (actual != expected)
                    {
                        throw new InvalidOperationException($"Unstable {phase} output at {names[idx]}");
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
            w.WriteNumber("modules", n);
            w.WriteNumber("timed_cases", indices.Count);
            w.WriteStartArray("names");
            foreach (var nm in names) w.WriteStringValue(nm);
            w.WriteEndArray();
            w.WriteStartArray("fingerprints");
            foreach (var fp in expectedAst) w.WriteStringValue(fp);
            w.WriteEndArray();
            w.WriteStartArray("json_fingerprints");
            foreach (var fp in expectedJson) w.WriteStringValue(fp);
            w.WriteEndArray();
            w.WriteStartObject("phases");
            foreach (string phase in phases)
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
