using System;
using System.Buffers.Binary;
using System.Numerics;

namespace Test.CryptoSha3256FFICheatcode;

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

    private static void KeccakF1600InPlace(Span<ulong> s)
    {
        ulong[] rcTable = RoundConstants;
        for (int r = 0; r < 24; r++)
        {
            ulong c0 = s[0] ^ s[5] ^ s[10] ^ s[15] ^ s[20];
            ulong c1 = s[1] ^ s[6] ^ s[11] ^ s[16] ^ s[21];
            ulong c2 = s[2] ^ s[7] ^ s[12] ^ s[17] ^ s[22];
            ulong c3 = s[3] ^ s[8] ^ s[13] ^ s[18] ^ s[23];
            ulong c4 = s[4] ^ s[9] ^ s[14] ^ s[19] ^ s[24];

            ulong d0 = c4 ^ BitOperations.RotateLeft(c1, 1);
            ulong d1 = c0 ^ BitOperations.RotateLeft(c2, 1);
            ulong d2 = c1 ^ BitOperations.RotateLeft(c3, 1);
            ulong d3 = c2 ^ BitOperations.RotateLeft(c4, 1);
            ulong d4 = c3 ^ BitOperations.RotateLeft(c0, 1);

            ulong t00 = s[0] ^ d0;  ulong t10 = s[1] ^ d1;  ulong t20 = s[2] ^ d2;  ulong t30 = s[3] ^ d3;  ulong t40 = s[4] ^ d4;
            ulong t01 = s[5] ^ d0;  ulong t11 = s[6] ^ d1;  ulong t21 = s[7] ^ d2;  ulong t31 = s[8] ^ d3;  ulong t41 = s[9] ^ d4;
            ulong t02 = s[10] ^ d0; ulong t12 = s[11] ^ d1; ulong t22 = s[12] ^ d2; ulong t32 = s[13] ^ d3; ulong t42 = s[14] ^ d4;
            ulong t03 = s[15] ^ d0; ulong t13 = s[16] ^ d1; ulong t23 = s[17] ^ d2; ulong t33 = s[18] ^ d3; ulong t43 = s[19] ^ d4;
            ulong t04 = s[20] ^ d0; ulong t14 = s[21] ^ d1; ulong t24 = s[22] ^ d2; ulong t34 = s[23] ^ d3; ulong t44 = s[24] ^ d4;

            ulong b00 = t00;
            ulong b10 = BitOperations.RotateLeft(t11, 44);
            ulong b20 = BitOperations.RotateLeft(t22, 43);
            ulong b30 = BitOperations.RotateLeft(t33, 21);
            ulong b40 = BitOperations.RotateLeft(t44, 14);

            ulong b01 = BitOperations.RotateLeft(t30, 28);
            ulong b11 = BitOperations.RotateLeft(t41, 20);
            ulong b21 = BitOperations.RotateLeft(t02, 3);
            ulong b31 = BitOperations.RotateLeft(t13, 45);
            ulong b41 = BitOperations.RotateLeft(t24, 61);

            ulong b02 = BitOperations.RotateLeft(t10, 1);
            ulong b12 = BitOperations.RotateLeft(t21, 6);
            ulong b22 = BitOperations.RotateLeft(t32, 25);
            ulong b32 = BitOperations.RotateLeft(t43, 8);
            ulong b42 = BitOperations.RotateLeft(t04, 18);

            ulong b03 = BitOperations.RotateLeft(t40, 27);
            ulong b13 = BitOperations.RotateLeft(t01, 36);
            ulong b23 = BitOperations.RotateLeft(t12, 10);
            ulong b33 = BitOperations.RotateLeft(t23, 15);
            ulong b43 = BitOperations.RotateLeft(t34, 56);

            ulong b04 = BitOperations.RotateLeft(t20, 62);
            ulong b14 = BitOperations.RotateLeft(t31, 55);
            ulong b24 = BitOperations.RotateLeft(t42, 39);
            ulong b34 = BitOperations.RotateLeft(t03, 41);
            ulong b44 = BitOperations.RotateLeft(t14, 2);

            s[0] = (b00 ^ ((~b10) & b20)) ^ rcTable[r];
            s[1] = b10 ^ ((~b20) & b30);
            s[2] = b20 ^ ((~b30) & b40);
            s[3] = b30 ^ ((~b40) & b00);
            s[4] = b40 ^ ((~b00) & b10);

            s[5] = b01 ^ ((~b11) & b21);
            s[6] = b11 ^ ((~b21) & b31);
            s[7] = b21 ^ ((~b31) & b41);
            s[8] = b31 ^ ((~b41) & b01);
            s[9] = b41 ^ ((~b01) & b11);

            s[10] = b02 ^ ((~b12) & b22);
            s[11] = b12 ^ ((~b22) & b32);
            s[12] = b22 ^ ((~b32) & b42);
            s[13] = b32 ^ ((~b42) & b02);
            s[14] = b42 ^ ((~b02) & b12);

            s[15] = b03 ^ ((~b13) & b23);
            s[16] = b13 ^ ((~b23) & b33);
            s[17] = b23 ^ ((~b33) & b43);
            s[18] = b33 ^ ((~b43) & b03);
            s[19] = b43 ^ ((~b03) & b13);

            s[20] = b04 ^ ((~b14) & b24);
            s[21] = b14 ^ ((~b24) & b34);
            s[22] = b24 ^ ((~b34) & b44);
            s[23] = b34 ^ ((~b44) & b04);
            s[24] = b44 ^ ((~b04) & b14);
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        var fixture = new byte[n];
        for (int i = 0; i < n; i++)
        {
            fixture[i] = (byte)((i * 31 + 17) & 0xFF);
        }

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < fixture.Length ? count : fixture.Length);
            ReadOnlySpan<byte> msg = fixture.AsSpan(0, k);

            Span<ulong> s = stackalloc ulong[25];
            s.Clear();

            int off = 0;
            while (off + 136 <= k)
            {
                for (int i = 0; i < 17; i++)
                {
                    s[i] ^= BinaryPrimitives.ReadUInt64LittleEndian(msg.Slice(off + i * 8, 8));
                }
                KeccakF1600InPlace(s);
                off += 136;
            }

            Span<byte> finalBlock = stackalloc byte[136];
            finalBlock.Clear();
            int rem = k - off;
            if (rem > 0) msg.Slice(off, rem).CopyTo(finalBlock);
            finalBlock[rem] ^= 0x06;
            finalBlock[135] ^= 0x80;

            for (int i = 0; i < 17; i++)
            {
                s[i] ^= BinaryPrimitives.ReadUInt64LittleEndian(finalBlock.Slice(i * 8, 8));
            }
            KeccakF1600InPlace(s);

            return unchecked((int)(uint)s[0]);
        };
    }
}
