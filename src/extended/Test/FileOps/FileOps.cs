using System;
using System.IO;
using System.Text;

namespace Test.FileOps;

public static class FFI
{
    private static readonly UTF8Encoding Utf8NoBom = new UTF8Encoding(false);

    public static void WriteFileSync(string path, string content)
    {
        string? dir = Path.GetDirectoryName(path);
        if (!string.IsNullOrEmpty(dir))
        {
            Directory.CreateDirectory(dir);
        }
        File.WriteAllText(path, content, Utf8NoBom);
    }

    public static string ReadFileSync(string path) =>
        File.ReadAllText(path, Utf8NoBom);

    public static void LoopE(int n, Action action)
    {
        for (int i = 0; i < n; i++)
        {
            action();
        }
    }
}
