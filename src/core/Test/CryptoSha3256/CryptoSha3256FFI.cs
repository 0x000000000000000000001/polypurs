using System;
using System.Buffers.Binary;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;

namespace Test.CryptoSha3256FFI;

public static class FFI
{
    private static readonly ulong[] RoundConstants =
    {
        0x0000000000000001UL, 0x0000000000008082UL, 0x800000000000808AUL, 0x8000000080008000UL,
        0x000000000000808BUL, 0x0000000080000001UL, 0x8000000080008081UL, 0x8000000000008009UL,
        0x000000000000008AUL, 0x0000000000000088UL, 0x0000000080008009UL, 0x000000008000000AUL,
        0x000000008000808BUL, 0x800000000000008BUL, 0x8000000000008089UL, 0x8000000000008003UL,
        0x8000000000008002UL, 0x8000000000000080UL, 0x000000000000800AUL, 0x800000008000000AUL,
        0x8000000080008081UL, 0x8000000000008080UL, 0x0000000080000001UL, 0x8000000080008008UL,
    };

    private static readonly int[] RotOffsets =
    {
        0, 1, 62, 28, 27,
        36, 44, 6, 55, 20,
        3, 10, 43, 25, 39,
        41, 45, 15, 21, 8,
        18, 2, 61, 56, 14,
    };

    private static readonly int[] PiSrc = Enumerable.Range(0, 5)
        .SelectMany(y => Enumerable.Range(0, 5).Select(x => x * 5 + ((x + 3 * y) % 5)))
        .ToArray();

    private static readonly ulong[] ZeroState = new ulong[25];

    private static ulong[] KeccakRound(ulong[] s, ulong rc)
    {
        ulong c0 = s[0] ^ s[5] ^ s[10] ^ s[15] ^ s[20];
        ulong c1 = s[1] ^ s[6] ^ s[11] ^ s[16] ^ s[21];
        ulong c2 = s[2] ^ s[7] ^ s[12] ^ s[17] ^ s[22];
        ulong c3 = s[3] ^ s[8] ^ s[13] ^ s[18] ^ s[23];
        ulong c4 = s[4] ^ s[9] ^ s[14] ^ s[19] ^ s[24];

        ulong[] d =
        {
            c4 ^ BitOperations.RotateLeft(c1, 1),
            c0 ^ BitOperations.RotateLeft(c2, 1),
            c1 ^ BitOperations.RotateLeft(c3, 1),
            c2 ^ BitOperations.RotateLeft(c4, 1),
            c3 ^ BitOperations.RotateLeft(c0, 1),
        };

        ulong[] t = Enumerable.Range(0, 25).Select(i => s[i] ^ d[i % 5]).ToArray();
        ulong[] b = Enumerable.Range(0, 25).Select(i =>
        {
            int src = PiSrc[i];
            return BitOperations.RotateLeft(t[src], RotOffsets[src]);
        }).ToArray();

        ulong[] a = Enumerable.Range(0, 25).Select(i =>
        {
            int y5 = (i / 5) * 5;
            int x = i % 5;
            ulong v = b[y5 + x] ^ ((~b[y5 + ((x + 1) % 5)]) & b[y5 + ((x + 2) % 5)]);
            return i == 0 ? (v ^ rc) : v;
        }).ToArray();

        return a;
    }

    private static ulong[] KeccakF1600(ulong[] state) =>
        RoundConstants.Aggregate(state, KeccakRound);

    private static ulong[] AbsorbBlock(ulong[] state, byte[] block)
    {
        ulong[] mixed = Enumerable.Range(0, 25).Select(i =>
            i < 17
                ? state[i] ^ BinaryPrimitives.ReadUInt64LittleEndian(block.AsSpan(i * 8, 8))
                : state[i]).ToArray();
        return KeccakF1600(mixed);
    }

    private static IEnumerable<byte[]> SplitBlocks(byte[] msg, int n)
    {
        int fullEnd = (n / 136) * 136;
        for (int off = 0; off < fullEnd; off += 136)
        {
            var blk = new byte[136];
            Buffer.BlockCopy(msg, off, blk, 0, 136);
            yield return blk;
        }
        int remLen = n - fullEnd;
        var finalBlk = new byte[136];
        if (remLen > 0) Buffer.BlockCopy(msg, fullEnd, finalBlk, 0, remLen);
        finalBlk[remLen] ^= 0x06;
        finalBlk[135] ^= 0x80;
        yield return finalBlk;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        byte[] fixture = Enumerable.Range(0, n)
            .Select(i => (byte)((i * 31 + 17) & 0xFF))
            .ToArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < fixture.Length ? count : fixture.Length);
            ulong[] fin = SplitBlocks(fixture, k).Aggregate(ZeroState, AbsorbBlock);
            return unchecked((int)(uint)fin[0]);
        };
    }
}
