using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.ListSortGuardStruct1000FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private sealed record Item(int Id, string Name, int Weight, int Tag, int[] Deps);

    private abstract record ListNode<T>;
    private sealed record Nil<T> : ListNode<T>;
    private sealed record Cons<T>(T Head, ListNode<T> Tail) : ListNode<T>;

    private abstract record Frame;
    private sealed record Emit(Item Item) : Frame;
    private sealed record Visit(int Key) : Frame;

    private static readonly ListNode<Item> EmptyItems = new Nil<Item>();
    private static readonly ListNode<Frame> EmptyFrames = new Nil<Frame>();

    private static Item MkItem(int i)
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
        return new Item(i, "mod_" + i, (i * 17 + 3) % 97, i % 7, deps);
    }

    private static ListNode<T> Reverse<T>(ListNode<T> list, ListNode<T> nil)
    {
        ListNode<T> acc = nil;
        while (list is Cons<T> c)
        {
            acc = new Cons<T>(c.Head, acc);
            list = c.Tail;
        }
        return acc;
    }

    private static ListNode<Frame> BuildRoots(Item[] items, int k)
    {
        ListNode<Frame> acc = EmptyFrames;
        for (int i = k - 1; i >= 0; i--)
        {
            acc = new Cons<Frame>(new Visit(items[i].Id), acc);
        }
        return acc;
    }

    private static ListNode<Item> TopoSort(
        ImmutableDictionary<int, (bool Visited, Item Item)> idx,
        ListNode<Frame> stk)
    {
        ListNode<Item> acc = EmptyItems;
        while (stk is Cons<Frame> top)
        {
            switch (top.Head)
            {
                case Emit e:
                    acc = new Cons<Item>(e.Item, acc);
                    stk = top.Tail;
                    break;
                case Visit v:
                    if (idx.TryGetValue(v.Key, out var entry) && !entry.Visited)
                    {
                        idx = idx.SetItem(v.Key, (true, entry.Item));
                        ListNode<Frame> nextStk = new Cons<Frame>(new Emit(entry.Item), top.Tail);
                        int[] deps = entry.Item.Deps;
                        for (int j = deps.Length - 1; j >= 0; j--)
                        {
                            nextStk = new Cons<Frame>(new Visit(deps[j]), nextStk);
                        }
                        stk = nextStk;
                    }
                    else
                    {
                        stk = top.Tail;
                    }
                    break;
                default:
                    stk = top.Tail;
                    break;
            }
        }
        return Reverse(acc, EmptyItems);
    }

    private static int FoldHash(ListNode<Item> sorted)
    {
        int acc = 0;
        while (sorted is Cons<Item> c)
        {
            Item it = c.Head;
            acc = (acc * 31 + it.Id * 7 + it.Weight + it.Tag) % Mod;
            sorted = c.Tail;
        }
        return acc;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Item[] items = Enumerable.Range(0, n).Select(MkItem).ToArray();
        ImmutableDictionary<int, (bool Visited, Item Item)> idx0 =
            items.ToImmutableDictionary(it => it.Id, it => (false, it));
        ListNode<Frame> roots0 = BuildRoots(items, n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < items.Length ? count : items.Length);
            if (k == items.Length)
            {
                return FoldHash(TopoSort(idx0, roots0));
            }
            ImmutableDictionary<int, (bool Visited, Item Item)> idx =
                items.Take(k).ToImmutableDictionary(it => it.Id, it => (false, it));
            ListNode<Frame> roots = BuildRoots(items, k);
            return FoldHash(TopoSort(idx, roots));
        };
    }
}
