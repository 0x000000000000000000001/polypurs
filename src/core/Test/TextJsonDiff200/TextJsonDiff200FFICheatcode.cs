using System;
using System.Collections.Generic;

namespace Test.TextJsonDiff200FFICheatcode;

public static class FFI
{
    private const byte TagNull = 0;
    private const byte TagBool = 1;
    private const byte TagInt = 2;
    private const byte TagStr = 3;
    private const byte TagObj = 4;

    private readonly struct JVal
    {
        public readonly byte Tag;
        public readonly int IntVal;
        public readonly string StrVal;
        public readonly Field[] ObjFields;

        public JVal(byte tag, int intVal, string strVal, Field[] objFields)
        {
            Tag = tag;
            IntVal = intVal;
            StrVal = strVal;
            ObjFields = objFields;
        }

        public static JVal Null => new JVal(TagNull, 0, null, null);
        public static JVal Bool(bool b) => new JVal(TagBool, b ? 1 : 0, null, null);
        public static JVal Int(int n) => new JVal(TagInt, n, null, null);
        public static JVal Str(string s) => new JVal(TagStr, 0, s, null);
        public static JVal Obj(Field[] fields) => new JVal(TagObj, 0, null, fields);
    }

    private readonly struct Field
    {
        public readonly string Key;
        public readonly JVal Val;

        public Field(string key, JVal val)
        {
            Key = key;
            Val = val;
        }
    }

    private const byte PatchAdd = 0;
    private const byte PatchRem = 1;
    private const byte PatchChg = 2;
    private const byte PatchNest = 3;

    private struct JPatch
    {
        public byte Kind;
        public JVal ChangedVal;
        public int Start;
        public int Len;
    }

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static Field[] MakeJObj(int variant, int i)
    {
        var meta = new Field[2];
        meta[0] = new Field("tag", JVal.Str(variant == 1 && i % 6 == 0 ? "new" : "old"));
        meta[1] = new Field("ver", JVal.Int(1 + (variant == 1 && i % 4 == 0 ? 1 : 0)));

        bool hasExtra = variant == 1 && i % 13 == 0;
        bool hasLegacy = variant == 0 && i % 11 == 0;
        int len = 4 + (hasExtra ? 1 : 0) + (hasLegacy ? 1 : 0);
        var top = new Field[len];
        int p = 0;
        if (hasExtra) top[p++] = new Field("extra", JVal.Int(i + 1));
        top[p++] = new Field("flag", JVal.Bool((i + variant * (i % 9 == 0 ? 1 : 0)) % 2 == 0));
        top[p++] = new Field("id", JVal.Int(i));
        if (hasLegacy) top[p++] = new Field("legacy", JVal.Null);
        top[p++] = new Field("meta", JVal.Obj(meta));
        top[p++] = new Field("score", JVal.Int((i * 13 + variant * (i % 5 == 0 ? 7 : 0)) % 500));
        return top;
    }

    private static bool JValEq(in JVal a, in JVal b)
    {
        if (a.Tag != b.Tag) return false;
        switch (a.Tag)
        {
            case TagNull: return true;
            case TagBool:
            case TagInt: return a.IntVal == b.IntVal;
            case TagStr: return string.Equals(a.StrVal, b.StrVal, StringComparison.Ordinal);
            case TagObj:
                Field[] fa = a.ObjFields;
                Field[] fb = b.ObjFields;
                if (fa.Length != fb.Length) return false;
                for (int i = 0; i < fa.Length; i++)
                {
                    if (!string.Equals(fa[i].Key, fb[i].Key, StringComparison.Ordinal)) return false;
                    if (!JValEq(in fa[i].Val, in fb[i].Val)) return false;
                }
                return true;
            default: return false;
        }
    }

    private static int Lookup(Field[] fields, string key)
    {
        int lo = 0;
        int hi = fields.Length;
        while (lo < hi)
        {
            int mid = (lo + hi) >> 1;
            int cmp = string.CompareOrdinal(fields[mid].Key, key);
            if (cmp == 0) return mid;
            if (cmp < 0) lo = mid + 1;
            else hi = mid;
        }
        return -1;
    }

    private static (int Start, int Len) DiffObj(Field[] a, Field[] b, List<JPatch> pool)
    {
        var local = new JPatch[a.Length + b.Length];
        int localLen = 0;

        for (int i = 0; i < a.Length; i++)
        {
            string k = a[i].Key;
            int bi = Lookup(b, k);
            if (bi < 0)
            {
                local[localLen++] = new JPatch { Kind = PatchRem };
            }
            else if (!JValEq(in a[i].Val, in b[bi].Val))
            {
                if (a[i].Val.Tag == TagObj && b[bi].Val.Tag == TagObj)
                {
                    var (st, ln) = DiffObj(a[i].Val.ObjFields, b[bi].Val.ObjFields, pool);
                    if (ln > 0)
                    {
                        local[localLen++] = new JPatch { Kind = PatchNest, Start = st, Len = ln };
                    }
                }
                else
                {
                    local[localLen++] = new JPatch { Kind = PatchChg, ChangedVal = b[bi].Val };
                }
            }
        }

        for (int i = 0; i < b.Length; i++)
        {
            if (Lookup(a, b[i].Key) < 0)
            {
                local[localLen++] = new JPatch { Kind = PatchAdd };
            }
        }

        int start = pool.Count;
        for (int i = 0; i < localLen; i++)
        {
            pool.Add(local[i]);
        }
        return (start, localLen);
    }

    private static int ScorePatch(List<JPatch> pool, int idx)
    {
        JPatch p = pool[idx];
        switch (p.Kind)
        {
            case PatchAdd: return 3;
            case PatchRem: return 5;
            case PatchChg:
                if (p.ChangedVal.Tag == TagInt) return 7 + Mod(p.ChangedVal.IntVal, 19);
                if (p.ChangedVal.Tag == TagBool) return p.ChangedVal.IntVal != 0 ? 11 : 13;
                return 17;
            case PatchNest:
                int acc = 1;
                int end = p.Start + p.Len;
                for (int i = p.Start; i < end; i++)
                {
                    acc = (acc * 3 + ScorePatch(pool, i)) % 1000003;
                }
                return acc;
            default:
                return 0;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        var lefts = new Field[n][];
        var rights = new Field[n][];
        for (int i = 0; i < n; i++)
        {
            lefts[i] = MakeJObj(0, i);
            rights[i] = MakeJObj(1, i);
        }

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < lefts.Length ? count : lefts.Length);
            var pool = new List<JPatch>(32);
            int total = 0;
            for (int i = 0; i < k; i++)
            {
                pool.Clear();
                var (start, len) = DiffObj(lefts[i], rights[i], pool);
                int end = start + len;
                for (int j = start; j < end; j++)
                {
                    total = (total * 7 + ScorePatch(pool, j)) % 1000003;
                }
            }
            return total;
        };
    }
}
