using System;
using System.Text;

namespace Test.TextJsonPrinter500FFICheatcode;

public static class FFI
{
    private readonly struct ItemFixture
    {
        public readonly int Id;
        public readonly byte[] NameBytes;
        public readonly bool Active;
        public readonly int Tag0;
        public readonly int Tag1;
        public readonly bool Tag2Null;

        public ItemFixture(int id, byte[] nameBytes, bool active, int tag0, int tag1, bool tag2Null)
        {
            Id = id;
            NameBytes = nameBytes;
            Active = active;
            Tag0 = tag0;
            Tag1 = tag1;
            Tag2Null = tag2Null;
        }
    }

    private static readonly byte[] PrefixId = Encoding.ASCII.GetBytes("\u007B\"id\":");
    private static readonly byte[] PrefixName = Encoding.ASCII.GetBytes(",\"name\":");
    private static readonly byte[] PrefixActiveTrue = Encoding.ASCII.GetBytes(",\"active\":true,\"tags\":[");
    private static readonly byte[] PrefixActiveFalse = Encoding.ASCII.GetBytes(",\"active\":false,\"tags\":[");
    private static readonly byte[] NullTail = Encoding.ASCII.GetBytes("null]\u007D");
    private static readonly byte[] StdTail = Encoding.ASCII.GetBytes("\"std\"]\u007D");

    private static void EnsureCapacity(ref byte[] buf, int needed)
    {
        if (needed <= buf.Length) return;
        int next = buf.Length * 2;
        while (next < needed) next *= 2;
        Array.Resize(ref buf, next);
    }

    private static void PushBytes(ref byte[] buf, ref int len, byte[] src)
    {
        EnsureCapacity(ref buf, len + src.Length);
        Buffer.BlockCopy(src, 0, buf, len, src.Length);
        len += src.Length;
    }

    private static void PushInt(ref byte[] buf, ref int len, int v)
    {
        EnsureCapacity(ref buf, len + 12);
        if (v == 0)
        {
            buf[len++] = (byte)'0';
            return;
        }
        if (v < 0)
        {
            buf[len++] = (byte)'-';
            v = -v;
        }
        int start = len;
        while (v > 0)
        {
            buf[len++] = (byte)('0' + (v % 10));
            v /= 10;
        }
        int lo = start;
        int hi = len - 1;
        while (lo < hi)
        {
            byte tmp = buf[lo];
            buf[lo] = buf[hi];
            buf[hi] = tmp;
            lo++;
            hi--;
        }
    }

    private static void PushEsc(ref byte[] buf, ref int len, byte[] src)
    {
        EnsureCapacity(ref buf, len + src.Length * 2 + 2);
        buf[len++] = (byte)'"';
        for (int i = 0; i < src.Length; i++)
        {
            byte b = src[i];
            if (b == (byte)'"')
            {
                buf[len++] = (byte)'\\';
                buf[len++] = (byte)'"';
            }
            else if (b == (byte)'\\')
            {
                buf[len++] = (byte)'\\';
                buf[len++] = (byte)'\\';
            }
            else if (b == (byte)'\n')
            {
                buf[len++] = (byte)'\\';
                buf[len++] = (byte)'n';
            }
            else
            {
                buf[len++] = b;
            }
        }
        buf[len++] = (byte)'"';
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        var items = new ItemFixture[n];
        for (int i = 0; i < n; i++)
        {
            string name = i % 7 == 0 ? "item_" + i + "\\\"ok" : "item_" + i;
            items[i] = new ItemFixture(
                i,
                Encoding.ASCII.GetBytes(name),
                (i & 1) == 0,
                i % 5,
                (i * 3) % 11,
                (i & 3) == 0);
        }

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < items.Length ? count : items.Length);
            int initCap = k * 96;
            if (initCap < 16384) initCap = 16384;
            var buf = new byte[initCap];
            int len = 0;

            buf[len++] = (byte)'[';
            for (int i = 0; i < k; i++)
            {
                if (i > 0)
                {
                    EnsureCapacity(ref buf, len + 1);
                    buf[len++] = (byte)',';
                }
                ref readonly ItemFixture it = ref items[i];
                PushBytes(ref buf, ref len, PrefixId);
                PushInt(ref buf, ref len, it.Id);
                PushBytes(ref buf, ref len, PrefixName);
                PushEsc(ref buf, ref len, it.NameBytes);
                PushBytes(ref buf, ref len, it.Active ? PrefixActiveTrue : PrefixActiveFalse);
                PushInt(ref buf, ref len, it.Tag0);
                EnsureCapacity(ref buf, len + 1);
                buf[len++] = (byte)',';
                PushInt(ref buf, ref len, it.Tag1);
                EnsureCapacity(ref buf, len + 1);
                buf[len++] = (byte)',';
                PushBytes(ref buf, ref len, it.Tag2Null ? NullTail : StdTail);
            }
            EnsureCapacity(ref buf, len + 1);
            buf[len++] = (byte)']';

            int h = 0;
            for (int i = 0; i < len; i++)
            {
                h = (h * 31 + buf[i]) % 1000003;
            }
            return (len * 17 + h) % 1000003;
        };
    }
}
