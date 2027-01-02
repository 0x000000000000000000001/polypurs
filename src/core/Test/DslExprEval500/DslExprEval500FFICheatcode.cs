using System;
using System.Runtime.CompilerServices;
using System.Text;

namespace Test.DslExprEval500FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;

    private static byte[][] BuildPrograms(int n)
    {
        byte[][] outArr = new byte[n][];
        for (int i = 0; i < n; i++)
        {
            int a = (i * 7 + 3) % 41 + 1;
            int b = (i * 11 + 5) % 29 + 1;
            int c = (i * 13 + 2) % 19 + 1;
            string s = $"let x = {a} * {b} + {c} in let y = x - {b} * 3 in if y ? (x + y) * {c} : x * 2 + {a}";
            outArr[i] = Encoding.ASCII.GetBytes(s);
        }
        return outArr;
    }

    private ref struct ExprParser
    {
        private readonly ReadOnlySpan<byte> _s;
        private int _pos;
        private readonly Span<int> _envStart;
        private readonly Span<int> _envLen;
        private readonly Span<int> _envVal;
        private int _nenv;

        public ExprParser(ReadOnlySpan<byte> s, Span<int> envStart, Span<int> envLen, Span<int> envVal)
        {
            _s = s;
            _pos = 0;
            _envStart = envStart;
            _envLen = envLen;
            _envVal = envVal;
            _nenv = 0;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private void SkipWs()
        {
            int p = _pos;
            ReadOnlySpan<byte> s = _s;
            while (p < s.Length && s[p] == (byte)' ') p++;
            _pos = p;
        }

        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        private static int PsMod(int a)
        {
            int r = a % Mod;
            return r < 0 ? r + Mod : r;
        }

        private int Atom()
        {
            SkipWs();
            if (_pos >= _s.Length) return 0;
            byte c = _s[_pos];
            if (c == (byte)'(')
            {
                _pos++;
                int v = Expr();
                SkipWs();
                if (_pos < _s.Length) _pos++;
                return v;
            }
            if (c >= (byte)'0' && c <= (byte)'9')
            {
                int v = 0;
                while (_pos < _s.Length)
                {
                    byte d = _s[_pos];
                    if (d < (byte)'0' || d > (byte)'9') break;
                    v = v * 10 + (d - (byte)'0');
                    _pos++;
                }
                return v;
            }
            int start = _pos;
            while (_pos < _s.Length)
            {
                byte ch = _s[_pos];
                if ((ch >= (byte)'a' && ch <= (byte)'z') || (ch >= (byte)'0' && ch <= (byte)'9'))
                {
                    _pos++;
                }
                else
                {
                    break;
                }
            }
            int len = _pos - start;
            ReadOnlySpan<byte> nm = _s.Slice(start, len);
            for (int i = _nenv - 1; i >= 0; i--)
            {
                if (_envLen[i] == len && _s.Slice(_envStart[i], len).SequenceEqual(nm))
                {
                    return _envVal[i];
                }
            }
            return 0;
        }

        private int Mul()
        {
            int lhs = Atom();
            while (true)
            {
                SkipWs();
                if (_pos < _s.Length && _s[_pos] == (byte)'*')
                {
                    _pos++;
                    int rhs = Atom();
                    lhs = PsMod(unchecked(lhs * rhs));
                }
                else
                {
                    break;
                }
            }
            return lhs;
        }

        private int Add()
        {
            int lhs = Mul();
            while (true)
            {
                SkipWs();
                if (_pos < _s.Length && _s[_pos] == (byte)'+')
                {
                    _pos++;
                    int rhs = Mul();
                    lhs = PsMod(unchecked(lhs + rhs));
                }
                else if (_pos < _s.Length && _s[_pos] == (byte)'-')
                {
                    _pos++;
                    int rhs = Mul();
                    lhs = PsMod(unchecked(lhs - rhs + Mod));
                }
                else
                {
                    break;
                }
            }
            return lhs;
        }

        public int Expr()
        {
            SkipWs();
            if (_pos + 4 <= _s.Length
                && _s[_pos] == (byte)'l'
                && _s[_pos + 1] == (byte)'e'
                && _s[_pos + 2] == (byte)'t'
                && _s[_pos + 3] == (byte)' ')
            {
                _pos += 4;
                SkipWs();
                int start = _pos;
                while (_pos < _s.Length)
                {
                    byte ch = _s[_pos];
                    if ((ch >= (byte)'a' && ch <= (byte)'z') || (ch >= (byte)'0' && ch <= (byte)'9'))
                    {
                        _pos++;
                    }
                    else
                    {
                        break;
                    }
                }
                int len = _pos - start;
                SkipWs();
                _pos++; // '='
                int rhs = Expr();
                SkipWs();
                _pos += 3; // "in "
                int saved = _nenv;
                _envStart[_nenv] = start;
                _envLen[_nenv] = len;
                _envVal[_nenv] = rhs;
                _nenv++;
                int body = Expr();
                _nenv = saved;
                return body;
            }
            if (_pos + 3 <= _s.Length
                && _s[_pos] == (byte)'i'
                && _s[_pos + 1] == (byte)'f'
                && _s[_pos + 2] == (byte)' ')
            {
                _pos += 3;
                int cond = Expr();
                SkipWs();
                _pos++; // '?'
                int tbr = Expr();
                SkipWs();
                _pos++; // ':'
                int fbr = Expr();
                return cond > 0 ? tbr : fbr;
            }
            return Add();
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        byte[][] progs = BuildPrograms(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < progs.Length ? count : progs.Length);
            Span<int> envStart = stackalloc int[16];
            Span<int> envLen = stackalloc int[16];
            Span<int> envVal = stackalloc int[16];
            int total = 0;
            for (int i = 0; i < k; i++)
            {
                var parser = new ExprParser(progs[i], envStart, envLen, envVal);
                total = (total * 31 + parser.Expr()) % Mod;
            }
            return total;
        };
    }
}
