using System;

namespace Test.PurePatternMatch10000FFICheatcode;

public static class FFI
{
    private readonly struct Op
    {
        public readonly byte Tag;
        public readonly int A;
        public readonly int B;
        public readonly int C;

        public Op(byte tag, int a, int b, int c)
        {
            Tag = tag;
            A = a;
            B = b;
            C = c;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        Op[] ops = new Op[size];
        for (int i = 0; i < size; i++)
        {
            ops[i] = (i % 6) switch
            {
                0 => new Op(0, i % 97, 0, 0),
                1 => new Op(1, i % 53, 0, 0),
                2 => new Op(2, i % 41, i % 29, 0),
                3 => new Op(3, i % 83, i % 19, 0),
                4 => new Op(4, i % 17, (i % 13) + 1, 0),
                _ => new Op(5, i % 3, i % 61, i % 37),
            };
        }
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, ops.Length);
            int acc = 0;
            for (int i = 0; i < n; i++)
            {
                Op op = ops[i];
                switch (op.Tag)
                {
                    case 0: acc += op.A; break;
                    case 1: acc -= op.A; break;
                    case 2: acc += op.A + op.B; break;
                    case 3: acc += op.A - op.B; break;
                    case 4: acc += op.A * op.B; break;
                    default: acc += op.A == 0 ? op.B : op.C; break;
                }
            }
            return acc;
        };
    }
}
