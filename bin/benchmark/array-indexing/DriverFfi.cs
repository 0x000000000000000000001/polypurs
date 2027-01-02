#nullable enable
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Text;
using System.Text.Encodings.Web;
using System.Text.Json;
using System.Threading;

namespace ArrayIndexingFfi;

public static class DriverFfi
{
    private static readonly double TicksToNs = 1_000_000_000.0 / Stopwatch.Frequency;
    private static int _sink;

    // FP-style C# FFI: boxed object[] with curried Func<> access and step helpers.
    [MethodImpl(MethodImplOptions.NoInlining)]
    private static int BoxedReadsFfi(object[] source, int size, int count, int start)
    {
        Func<object[], Func<int, int>> unsafeIndex = arr => i => (int)arr[i];
        Func<int, Func<int, int>> nextIndex = sz => i => i + 1 == sz ? 0 : i + 1;
        Func<int, Func<int, int>> addInt = a => b => unchecked(a + b);

        Func<int, int> read = unsafeIndex(source);
        Func<int, int> adv = nextIndex(size);
        int rem = count;
        int idx = start;
        int acc = 0;
        while (rem != 0)
        {
            acc = addInt(acc)(read(idx));
            idx = adv(idx);
            rem = addInt(rem)(-1);
        }
        return acc;
    }

    // FP-style C# FFI: unboxed int[] with curried Func<> access and step helpers.
    [MethodImpl(MethodImplOptions.NoInlining)]
    private static int NativeReadsFfi(int[] source, int size, int count, int start)
    {
        Func<int[], Func<int, int>> unsafeIndex = arr => i => arr[i];
        Func<int, Func<int, int>> nextIndex = sz => i => i + 1 == sz ? 0 : i + 1;
        Func<int, Func<int, int>> addInt = a => b => unchecked(a + b);

        Func<int, int> read = unsafeIndex(source);
        Func<int, int> adv = nextIndex(size);
        int rem = count;
        int idx = start;
        int acc = 0;
        while (rem != 0)
        {
            acc = addInt(acc)(read(idx));
            idx = adv(idx);
            rem = addInt(rem)(-1);
        }
        return acc;
    }

    // Imperative C# FFI: direct unboxed int[] tight loop (matching driver.c).
    [MethodImpl(MethodImplOptions.NoInlining)]
    private static int NativeReadsFficc(int[] source, int size, int count, int start)
    {
        int acc = 0;
        int idx = start;
        for (int rem = count; rem != 0; rem--)
        {
            acc = unchecked(acc + source[idx]);
            idx++;
            if (idx == size)
            {
                idx = 0;
            }
        }
        return acc;
    }

    private sealed record RowResult(
        string Mode,
        string Representation,
        int Size,
        int Accesses,
        int Seed,
        int Checksum,
        double[] NsPerAccess,
        double MinNsPerAccess,
        double MinUs);

    private static RowResult RunCase(
        string mode,
        string representation,
        int size,
        int accesses,
        int batches,
        int seed,
        int expected,
        Func<int> kernel)
    {
        int checksum = 0;
        for (int w = 0; w < 3; w++)
        {
            checksum = kernel();
            Volatile.Write(ref _sink, checksum);
            if (checksum != expected)
            {
                throw new InvalidOperationException(
                    $"Warmup checksum mismatch ({mode}/{representation}/size={size}): got {checksum}, expected {expected}");
            }
        }

        double[] nsPerAccess = new double[batches];
        double minNs = double.MaxValue;
        for (int b = 0; b < batches; b++)
        {
            long t0 = Stopwatch.GetTimestamp();
            checksum = kernel();
            long dtTicks = Stopwatch.GetTimestamp() - t0;
            Volatile.Write(ref _sink, checksum);
            if (checksum != expected || dtTicks <= 0)
            {
                throw new InvalidOperationException(
                    $"Measured checksum/timing invalid ({mode}/{representation}/size={size}): got {checksum}, expected {expected}, ticks={dtTicks}");
            }
            double ns = (dtTicks * TicksToNs) / accesses;
            nsPerAccess[b] = ns;
            if (ns < minNs)
            {
                minNs = ns;
            }
        }

        double minUs = (minNs * accesses) / 1000.0;
        return new RowResult(mode, representation, size, accesses, seed, checksum, nsPerAccess, minNs, minUs);
    }

    public static int Main(string[] args)
    {
        string mode = args.Length > 0 ? args[0] : "ffi";
        int accesses = args.Length > 1 ? int.Parse(args[1], CultureInfo.InvariantCulture) : (1 << 23);
        int batches = args.Length > 2 ? int.Parse(args[2], CultureInfo.InvariantCulture) : 10;
        int seed = args.Length > 3 ? int.Parse(args[3], CultureInfo.InvariantCulture) : 5;

        if ((mode != "ffi" && mode != "fficc")
            || accesses < 16384
            || accesses > (1 << 23)
            || batches < 3
            || seed < 0
            || seed > 1000)
        {
            Console.Error.WriteLine("invalid mode, accesses, batches or seed");
            return 1;
        }

        int[] sizes = new[] { 16, 1024, 16384 };
        var rows = new List<RowResult>(6);
        double boxed16384Us = 0.0;
        double native16384Us = 0.0;

        foreach (int size in sizes)
        {
            int[] nativeSource = new int[size];
            object[] boxedSource = new object[size];
            int sumAll = 0;
            for (int i = 0; i < size; i++)
            {
                int v = ((i * 17 + seed * 31) % 251) + 1;
                nativeSource[i] = v;
                boxedSource[i] = v;
                sumAll = unchecked(sumAll + v);
            }
            int start = seed % size;
            int rem = accesses % size;
            int remSum = 0;
            for (int i = 0; i < rem; i++)
            {
                remSum = unchecked(remSum + nativeSource[(start + i) % size]);
            }
            int expected = unchecked(sumAll * (accesses / size) + remSum);

            if (mode == "ffi")
            {
                var nativeRow = RunCase(
                    mode,
                    "native",
                    size,
                    accesses,
                    batches,
                    seed,
                    expected,
                    () => NativeReadsFfi(nativeSource, size, accesses, start));
                var boxedRow = RunCase(
                    mode,
                    "boxed",
                    size,
                    accesses,
                    batches,
                    seed,
                    expected,
                    () => BoxedReadsFfi(boxedSource, size, accesses, start));
                rows.Add(nativeRow);
                rows.Add(boxedRow);
                if (size == 16384)
                {
                    native16384Us = nativeRow.MinUs;
                    boxed16384Us = boxedRow.MinUs;
                }
            }
            else
            {
                var nativeRow = RunCase(
                    mode,
                    "native",
                    size,
                    accesses,
                    batches,
                    seed,
                    expected,
                    () => NativeReadsFficc(nativeSource, size, accesses, start));
                rows.Add(nativeRow);
                if (size == 16384)
                {
                    native16384Us = nativeRow.MinUs;
                    boxed16384Us = nativeRow.MinUs;
                }
            }
        }

        using var ms = new MemoryStream();
        using (var w = new Utf8JsonWriter(ms, new JsonWriterOptions { Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping }))
        {
            w.WriteStartObject();
            w.WriteString("backend", "sharpurs-" + mode);
            w.WriteString("mode", mode);
            w.WriteNumber("accesses", accesses);
            w.WriteNumber("batches", batches);
            w.WriteNumber("seed", seed);
            w.WriteNumber("boxed_16384_us", boxed16384Us);
            w.WriteNumber("native_16384_us", native16384Us);
            w.WriteStartArray("rows");
            foreach (var r in rows)
            {
                w.WriteStartObject();
                w.WriteString("mode", r.Mode);
                w.WriteString("representation", r.Representation);
                w.WriteNumber("size", r.Size);
                w.WriteNumber("accesses", r.Accesses);
                w.WriteNumber("seed", r.Seed);
                w.WriteNumber("warmups", 3);
                w.WriteNumber("checksum", r.Checksum);
                w.WriteNumber("min_ns_per_access", r.MinNsPerAccess);
                w.WriteNumber("min_us", r.MinUs);
                w.WriteStartArray("ns_per_access");
                foreach (double ns in r.NsPerAccess)
                {
                    w.WriteNumberValue(ns);
                }
                w.WriteEndArray();
                w.WriteEndObject();
            }
            w.WriteEndArray();
            w.WriteString("dotnet", RuntimeInformation.FrameworkDescription);
            w.WriteEndObject();
        }

        Console.WriteLine(Encoding.UTF8.GetString(ms.ToArray()));
        return 0;
    }
}
