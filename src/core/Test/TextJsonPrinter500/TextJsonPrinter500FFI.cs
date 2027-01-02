using System;
using System.Linq;

namespace Test.TextJsonPrinter500FFI;

public static class FFI
{
    private abstract record Json;
    private sealed record JNull : Json;
    private sealed record JBool(bool Value) : Json;
    private sealed record JInt(int Value) : Json;
    private sealed record JStr(string Value) : Json;
    private sealed record JArr(Json[] Items) : Json;
    private sealed record JObj((string Key, Json Value)[] Fields) : Json;

    private static readonly Json NullVal = new JNull();

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static string EscapeStr(string s)
    {
        string body = string.Concat(s.Select(c => c switch
        {
            '"' => "\\\"",
            '\\' => "\\\\",
            '\n' => "\\n",
            _ => c.ToString(),
        }));
        return "\"" + body + "\"";
    }

    private static string PrintJson(Json j) => j switch
    {
        JNull => "null",
        JBool b => b.Value ? "true" : "false",
        JInt n => n.Value.ToString(),
        JStr s => EscapeStr(s.Value),
        JArr a => "[" + string.Join(",", a.Items.Select(PrintJson)) + "]",
        JObj o => "{" + string.Join(",", o.Fields.Select(kv => EscapeStr(kv.Key) + ":" + PrintJson(kv.Value))) + "}",
        _ => "null",
    };

    private static Json MkItem(int i)
    {
        string suffix = i % 7 == 0 ? "\\\"ok" : "";
        return new JObj(new (string, Json)[]
        {
            ("id", new JInt(i)),
            ("name", new JStr("item_" + i + suffix)),
            ("active", new JBool(i % 2 == 0)),
            ("tags", new JArr(new Json[]
            {
                new JInt(Mod(i, 5)),
                new JInt(Mod(i * 3, 11)),
                i % 4 == 0 ? NullVal : new JStr("std"),
            })),
        });
    }

    private static int HashStr(string s) =>
        s.Aggregate(0, (acc, c) => Mod(acc * 31 + c, 1000003));

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Json[] items = Enumerable.Range(0, n).Select(MkItem).ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < items.Length ? count : items.Length);
            Json doc = new JArr(items.Take(k).ToArray());
            string output = PrintJson(doc);
            return Mod(output.Length * 17 + HashStr(output), 1000003);
        };
    }
}
