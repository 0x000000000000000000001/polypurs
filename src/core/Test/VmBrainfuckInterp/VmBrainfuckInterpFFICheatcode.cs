using System;
using System.Text;

namespace Test.VmBrainfuckInterpFFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;
    private const string BfSource =
        "+++++++++++++++++++++++++[>++++++++++++++++++++++++++++++++++++++++[>+++>+<<-]>.[->>+<<]<<-]>.";

    private static int RunOnce(ReadOnlySpan<byte> src)
    {
        int len = src.Length;
        Span<byte> ops = len <= 256 ? stackalloc byte[256] : new byte[len];
        Span<int> jmp = len <= 256 ? stackalloc int[256] : new int[len];
        Span<int> stk = len <= 256 ? stackalloc int[64] : new int[len];
        int sp = 0;
        int nops = 0;

        for (int i = 0; i < len; i++)
        {
            byte c = src[i];
            switch (c)
            {
                case (byte)'>':
                case (byte)'<':
                case (byte)'+':
                case (byte)'-':
                case (byte)'.':
                    ops[nops++] = c;
                    break;
                case (byte)'[':
                    stk[sp++] = nops;
                    ops[nops++] = (byte)'[';
                    break;
                case (byte)']':
                    if (sp > 0)
                    {
                        int openPos = stk[--sp];
                        jmp[openPos] = nops;
                        jmp[nops] = openPos;
                        ops[nops++] = (byte)']';
                    }
                    break;
            }
        }

        Span<int> tape = stackalloc int[256];
        int pc = 0;
        int dp = 0;
        int acc = 0;

        while (pc < nops)
        {
            switch (ops[pc])
            {
                case (byte)'>':
                    dp++;
                    pc++;
                    break;
                case (byte)'<':
                    dp--;
                    pc++;
                    break;
                case (byte)'+':
                    tape[dp] = (tape[dp] + 1) & 255;
                    pc++;
                    break;
                case (byte)'-':
                    tape[dp] = (tape[dp] + 255) & 255;
                    pc++;
                    break;
                case (byte)'.':
                    acc = (acc * 31 + tape[dp]) % Mod;
                    pc++;
                    break;
                case (byte)'[':
                    pc = tape[dp] == 0 ? jmp[pc] + 1 : pc + 1;
                    break;
                case (byte)']':
                    pc = tape[dp] != 0 ? jmp[pc] + 1 : pc + 1;
                    break;
                default:
                    pc++;
                    break;
            }
        }
        return acc;
    }

    public static Func<object, object> MakeAction(int size)
    {
        byte[] srcBytes = Encoding.ASCII.GetBytes(BfSource);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < srcBytes.Length ? count : srcBytes.Length);
            return RunOnce(srcBytes.AsSpan(0, k));
        };
    }
}
