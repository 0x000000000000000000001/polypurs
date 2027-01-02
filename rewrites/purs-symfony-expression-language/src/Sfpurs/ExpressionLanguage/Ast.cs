using System;

namespace Sfpurs.ExpressionLanguage.Ast;

public static class FFI
{
    public static string RtrimDots(string s) => s.TrimEnd('.');

    public static string[] ArrSnoc(string s, string[] a)
    {
        var next = new string[a.Length + 1];
        Array.Copy(a, next, a.Length);
        next[a.Length] = s;
        return next;
    }
}
