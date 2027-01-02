using System;

namespace Test.ListSortGuardStruct1000FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;

    private readonly struct ItemData
    {
        public readonly int Id;
        public readonly string Name;
        public readonly int Weight;
        public readonly int Tag;
        public readonly int[] Deps;

        public ItemData(int id, string name, int weight, int tag, int[] deps)
        {
            Id = id;
            Name = name;
            Weight = weight;
            Tag = tag;
            Deps = deps;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        var items = new ItemData[n];
        for (int i = 0; i < n; i++)
        {
            int[] deps;
            if (i == 0)
            {
                deps = Array.Empty<int>();
            }
            else if (i == 1)
            {
                deps = new[] { 0 };
            }
            else if (i < 5)
            {
                deps = new[] { i - 1, i - 2 };
            }
            else
            {
                deps = new[] { i - 1, i - 2, (i * 7) % i, (i * 13 + 1) % i };
            }
            items[i] = new ItemData(i, "mod_" + i, (i * 17 + 3) % 97, i % 7, deps);
        }

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < items.Length ? count : items.Length);
            if (k == 0)
            {
                return 0;
            }

            bool[] visited = new bool[k];
            int[] stk = new int[k * 6 + 16];
            int sp = 0;
            for (int i = k - 1; i >= 0; i--)
            {
                stk[sp++] = i;
            }

            int acc = 0;
            while (sp > 0)
            {
                int top = stk[--sp];
                if (top < 0)
                {
                    ref readonly ItemData it = ref items[~top];
                    acc = (acc * 31 + it.Id * 7 + it.Weight + it.Tag) % Mod;
                }
                else if (top < k && !visited[top])
                {
                    visited[top] = true;
                    int[] deps = items[top].Deps;
                    int needed = sp + 1 + deps.Length;
                    if (needed > stk.Length)
                    {
                        Array.Resize(ref stk, Math.Max(stk.Length * 2, needed));
                    }
                    stk[sp++] = ~top;
                    for (int j = deps.Length - 1; j >= 0; j--)
                    {
                        stk[sp++] = deps[j];
                    }
                }
            }
            return acc;
        };
    }
}
