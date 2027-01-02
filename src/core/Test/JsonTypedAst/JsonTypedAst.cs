using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Text;
using System.Text.Encodings.Web;
using System.Text.Json;
using System.Threading;

namespace Test.JsonTypedAst;

public static class FFI
{
    private static readonly double TicksToMicros = 1_000_000.0 / Stopwatch.Frequency;
    private static object? _diagnosticSink;

    private static readonly JsonDocumentOptions DocOptions = new JsonDocumentOptions { MaxDepth = 4096 };

    private static string CanonicalHash(string text)
    {
        using var doc = JsonDocument.Parse(text, DocOptions);
        var sb = new StringBuilder(text.Length + 64);
        WriteCanonical(doc.RootElement, sb);
        byte[] bytes = Encoding.UTF8.GetBytes(sb.ToString());
        byte[] hash = SHA256.HashData(bytes);
        return Convert.ToHexString(hash).ToLowerInvariant();
    }

    private static void WriteCanonical(JsonElement el, StringBuilder sb)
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
                    WriteCanonical(props[i].Value, sb);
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
                    WriteCanonical(item, sb);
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

    public static void Drive(
        Func<string, object> parse,
        Func<object, object> decode,
        Func<string, object> decodeText,
        Func<object, string> encode,
        Func<object, string> fingerprint)
    {
        string corpusPath = Environment.GetEnvironmentVariable("DIAG_CORPUS")
            ?? throw new InvalidOperationException("DIAG_CORPUS environment variable is not set");
        string rawCorpus = File.ReadAllText(corpusPath, Encoding.UTF8);

        var contents = new List<string>();
        using (var doc = JsonDocument.Parse(rawCorpus))
        {
            foreach (var item in doc.RootElement.EnumerateArray())
            {
                contents.Add(item.GetProperty("contents").GetString() ?? string.Empty);
            }
        }

        int n = contents.Count;
        var parsed = new object[n];
        var expectedJson = new string[n];
        var expectedAst = new string[n];

        for (int i = 0; i < n; i++)
        {
            parsed[i] = parse(contents[i]);
            expectedJson[i] = CanonicalHash(contents[i]);
            object decoded = decode(parsed[i]);
            string raw = fingerprint(decoded);
            expectedAst[i] = CanonicalHash(raw);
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
            var results = new object[n];

            for (int pass = 0; pass < 7; pass++)
            {
                long allocBefore = GC.GetTotalAllocatedBytes(true);
                long start = Stopwatch.GetTimestamp();
                for (int i = 0; i < n; i++)
                {
                    object res = phase switch
                    {
                        "parse" => parse(contents[i]),
                        "decode" => decode(parsed[i]),
                        "combined" => decodeText(contents[i]),
                        _ => throw new InvalidOperationException("unknown phase " + phase),
                    };
                    results[i] = res;
                    Volatile.Write(ref _diagnosticSink, res);
                }
                double elapsed = (Stopwatch.GetTimestamp() - start) * TicksToMicros;
                long allocAfter = GC.GetTotalAllocatedBytes(true);

                for (int i = 0; i < n; i++)
                {
                    string actual = phase == "parse" ? encode(results[i]) : fingerprint(results[i]);
                    string expected = phase == "parse" ? expectedJson[i] : expectedAst[i];
                    if (CanonicalHash(actual) != expected)
                    {
                        throw new InvalidOperationException("Unstable " + phase + " output");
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
            w.WriteString("backend", "sharpurs");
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
    }
}
