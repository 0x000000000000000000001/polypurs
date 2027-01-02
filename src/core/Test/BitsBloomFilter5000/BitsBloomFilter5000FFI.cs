using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.BitsBloomFilter5000FFI;

public static class FFI
{
    // Persistent 2-level immutable 16384-bit array: 32 blocks x 32 ushort words = 1024 words.
    private sealed record PersistentBits(ImmutableArray<ImmutableArray<ushort>> Blocks)
    {
        private static readonly ImmutableArray<ushort> ZeroBlock =
            ImmutableArray.Create(new ushort[32]);

        public static readonly PersistentBits Empty =
            new PersistentBits(Enumerable.Repeat(ZeroBlock, 32).ToImmutableArray());

        public PersistentBits SetBit(int pos)
        {
            int wIdx = (int)((uint)pos >> 4);
            ushort mask = (ushort)(1 << (pos & 15));
            int bi = wIdx >> 5;
            int wi = wIdx & 31;
            var block = Blocks[bi];
            ushort cur = block[wi];
            if ((cur & mask) != 0) return this;
            return new PersistentBits(Blocks.SetItem(bi, block.SetItem(wi, (ushort)(cur | mask))));
        }

        public bool GetBit(int pos)
        {
            int wIdx = (int)((uint)pos >> 4);
            ushort mask = (ushort)(1 << (pos & 15));
            return (Blocks[wIdx >> 5][wIdx & 31] & mask) != 0;
        }
    }

    private static int H1(int x) =>
        unchecked((x * 26543 + 17) ^ (int)((uint)x >> 4)) & 16383;

    private static int H2(int x) =>
        unchecked((x * 15973 + 97) ^ (int)((uint)x >> 6)) & 16383;

    private static int H3(int x) =>
        unchecked((x * 31337 + 53) ^ (int)((uint)x >> 3)) & 16383;

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : count;
            PersistentBits bits = Enumerable.Range(0, n).Aggregate(
                PersistentBits.Empty,
                (bs, i) =>
                {
                    int key = i * 2;
                    return bs.SetBit(H1(key)).SetBit(H2(key)).SetBit(H3(key));
                });
            return Enumerable.Range(0, n * 2).Aggregate(
                0,
                (hits, i) => bits.GetBit(H1(i)) && bits.GetBit(H2(i)) && bits.GetBit(H3(i))
                    ? hits + 1
                    : hits);
        };
    }
}
