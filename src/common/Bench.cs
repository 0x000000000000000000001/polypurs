using System;
using System.Diagnostics;
using System.Globalization;
using System.Runtime.CompilerServices;
using System.Threading;

namespace Bench;

public static class FFI
{
    private static readonly long StartTimestamp = Stopwatch.GetTimestamp();
    private static readonly double TicksToMicros = 1_000_000.0 / Stopwatch.Frequency;
    private static readonly bool BenchMemstats = Environment.GetEnvironmentVariable("POLYPURS_MEMSTATS") == "1";

    private static int _benchmarkResult;
    private static Func<int>? _lastMemAct;
    private static int _lastMemIters;
    private static int _memstatsIndex;

    public static double BenchNow() =>
        (Stopwatch.GetTimestamp() - StartTimestamp) * TicksToMicros;

    public static string FormatNumber(double n)
    {
        if (BenchMemstats && _lastMemAct is Func<int> act)
        {
            int probe = _lastMemIters;
            _lastMemAct = null;
            if (probe > 32) probe = 32;
            if (probe < 1) probe = 1;
            long before = GC.GetAllocatedBytesForCurrentThread();
            for (int i = 0; i < probe; i++)
            {
                int r = act();
                Volatile.Write(ref _benchmarkResult, r);
            }
            long after = GC.GetAllocatedBytesForCurrentThread();
            long bytesPerOp = (after - before) / probe;
            Console.Error.WriteLine($"POLYPURS_MEMSTATS {_memstatsIndex} {bytesPerOp} 0");
            _memstatsIndex++;
        }
        return n.ToString("F6", CultureInfo.InvariantCulture);
    }

    public static Func<object> Opaque(object a) =>
        () => OpaqueValue(a);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static object OpaqueValue(object a) => a;

    public static double MeasureBatch(int iterations, int expected, Func<int> act)
    {
        int result = 0;
        long start = Stopwatch.GetTimestamp();
        for (int i = 0; i < iterations; i++)
        {
            result = act();
            Volatile.Write(ref _benchmarkResult, result);
        }
        double elapsed = (Stopwatch.GetTimestamp() - start) * TicksToMicros;
        if (result != expected)
        {
            throw new InvalidOperationException($"Unstable benchmark result: got {result}, expected {expected}");
        }
        if (BenchMemstats)
        {
            _lastMemAct = act;
            _lastMemIters = iterations;
        }
        return elapsed / iterations;
    }
}
