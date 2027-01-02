using System;
using System.Collections.Generic;

namespace Test.GeomRectSweep500FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private struct REvent
    {
        public int X;
        public int Y1;
        public int Y2;
        public int Delta;
    }

    private readonly struct EventXComparer : IComparer<REvent>
    {
        public int Compare(REvent a, REvent b) => a.X.CompareTo(b.X);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int rectCount = size < 0 ? 0 : size;
        REvent[] events = new REvent[rectCount * 2];
        int pos = 0;
        for (int i = 0; i < rectCount; i++)
        {
            int x1 = (i * 37 + 11) % 420;
            int y1 = (i * 53 + 7) % 420;
            int w = 10 + (i * 19 + 3) % 70;
            int h = 10 + (i * 23 + 5) % 70;
            events[pos++] = new REvent { X = x1, Y1 = y1, Y2 = y1 + h, Delta = 1 };
            events[pos++] = new REvent { X = x1 + w, Y1 = y1, Y2 = y1 + h, Delta = -1 };
        }

        return countObj =>
        {
            int count = (int)countObj;
            int m = Math.Min((count < 0 ? 0 : count) * 2, events.Length);
            REvent[] sorted = new REvent[m];
            Array.Copy(events, sorted, m);
            Array.Sort(sorted, default(EventXComparer));

            Span<int> cover = stackalloc int[500];
            cover.Clear();
            int prevX = 0;
            int active = 0;
            int area = 0;
            for (int i = 0; i < m; i++)
            {
                REvent ev = sorted[i];
                area = (area + (ev.X - prevX) * active) % ModVal;
                int yEnd = ev.Y2;
                int delta = ev.Delta;
                for (int y = ev.Y1; y < yEnd; y++)
                {
                    int c = cover[y];
                    int c2 = c + delta;
                    cover[y] = c2;
                    if (c == 0 && c2 > 0) active++;
                    else if (c > 0 && c2 == 0) active--;
                }
                prevX = ev.X;
            }
            return area;
        };
    }
}
