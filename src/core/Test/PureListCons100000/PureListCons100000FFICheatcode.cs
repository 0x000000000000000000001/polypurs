using System;

namespace Test.PureListCons100000FFICheatcode;

public static class FFI
{
    private struct Node
    {
        public int Head;
        public int Next;
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            if (count <= 0) return 0;
            Node[] nodes = new Node[count];
            int head = -1;
            for (int n = count; n > 0; n--)
            {
                int slot = n - 1;
                nodes[slot].Head = (n % 1000) + 1;
                nodes[slot].Next = head;
                head = slot;
            }
            int total = 0;
            int idx = 0;
            for (int cur = head; cur >= 0; cur = nodes[cur].Next)
            {
                total += (1 + (idx & 1)) * nodes[cur].Head;
                idx++;
            }
            return total;
        };
    }
}
