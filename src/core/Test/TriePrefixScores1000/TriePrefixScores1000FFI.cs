using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.TriePrefixScores1000FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private sealed record TrieNode(int Count, ImmutableArray<TrieNode> Children);

    private static readonly ImmutableArray<TrieNode> EmptyChildren =
        ImmutableArray.Create<TrieNode>(null, null, null, null, null, null, null, null);

    private static readonly TrieNode EmptyRoot = new TrieNode(0, EmptyChildren);

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static TrieNode InsertWord(TrieNode node, ImmutableArray<byte> word, int pos)
    {
        if (pos >= word.Length) return node;
        int idx = word[pos];
        TrieNode existing = node.Children[idx];
        TrieNode bumped = existing != null
            ? new TrieNode(existing.Count + 1, existing.Children)
            : new TrieNode(1, EmptyChildren);
        TrieNode child = InsertWord(bumped, word, pos + 1);
        return new TrieNode(node.Count, node.Children.SetItem(idx, child));
    }

    private static int ScoreWord(TrieNode node, ImmutableArray<byte> word, int pos, int acc)
    {
        if (pos >= word.Length) return acc;
        TrieNode nxt = node.Children[word[pos]];
        return nxt == null ? acc : ScoreWord(nxt, word, pos + 1, acc + nxt.Count);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        var words = Enumerable.Range(0, n0)
            .Select(i =>
            {
                int len = 4 + (i % 5);
                return Enumerable.Range(0, len)
                    .Select(j => (byte)Mod(i * (j + 3) + j * 5 + 1, 8))
                    .ToImmutableArray();
            })
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > words.Length ? words.Length : count);
            var slice = words.Take(k);
            TrieNode root = slice.Aggregate(EmptyRoot, (trie, w) => InsertWord(trie, w, 0));
            return slice.Aggregate(0, (acc, w) => Mod(acc * 7 + ScoreWord(root, w, 0, 0), ModVal));
        };
    }
}
