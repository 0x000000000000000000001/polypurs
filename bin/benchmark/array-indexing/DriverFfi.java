import java.util.Locale;
import java.util.function.Function;
import java.util.function.IntFunction;
import java.util.function.IntUnaryOperator;

/**
 * FP-style (ffi) and imperative (fficc) Java FFI kernels for the Array Indexing diagnostic.
 * Usage: java DriverFfi [ffi|fficc] [accesses=8388608] [batches=10] [seed=5]
 */
public final class DriverFfi {
    private static final int[] SIZES = { 16, 1024, 16384 };
    private static volatile int sink;

    // FP-style Java FFI (boxed): Integer[] with curried functional access/step helpers.
    private static int boxedReadsFfi(Integer[] source, int size, int count, int start) {
        Function<Integer[], IntUnaryOperator> unsafeIndex = arr -> i -> arr[i];
        IntFunction<IntUnaryOperator> nextIndex = sz -> i -> (i + 1 == sz ? 0 : i + 1);
        IntFunction<IntUnaryOperator> addInt = a -> b -> a + b;
        IntUnaryOperator read = unsafeIndex.apply(source);
        IntUnaryOperator adv = nextIndex.apply(size);
        int rem = count;
        int idx = start;
        int acc = 0;
        while (rem != 0) {
            acc = addInt.apply(acc).applyAsInt(read.applyAsInt(idx));
            idx = adv.applyAsInt(idx);
            rem = addInt.apply(rem).applyAsInt(-1);
        }
        return acc;
    }

    // FP-style Java FFI (native): int[] with curried functional access/step helpers.
    private static int nativeReadsFfi(int[] source, int size, int count, int start) {
        Function<int[], IntUnaryOperator> unsafeIndex = arr -> i -> arr[i];
        IntFunction<IntUnaryOperator> nextIndex = sz -> i -> (i + 1 == sz ? 0 : i + 1);
        IntFunction<IntUnaryOperator> addInt = a -> b -> a + b;
        IntUnaryOperator read = unsafeIndex.apply(source);
        IntUnaryOperator adv = nextIndex.apply(size);
        int rem = count;
        int idx = start;
        int acc = 0;
        while (rem != 0) {
            acc = addInt.apply(acc).applyAsInt(read.applyAsInt(idx));
            idx = adv.applyAsInt(idx);
            rem = addInt.apply(rem).applyAsInt(-1);
        }
        return acc;
    }

    // Imperative Java FFI: direct tight loop over primitive int[].
    private static int nativeReadsFficc(int[] source, int size, int count, int start) {
        int acc = 0;
        int idx = start;
        for (int rem = count; rem != 0; rem--) {
            acc += source[idx];
            idx++;
            if (idx == size) {
                idx = 0;
            }
        }
        return acc;
    }

    private static int oracle(int[] source, int size, int count, int start) {
        long sumAll = 0;
        for (int i = 0; i < size; i++) {
            sumAll += source[i];
        }
        long remSum = 0;
        int rem = count % size;
        for (int i = 0; i < rem; i++) {
            remSum += source[(start + i) % size];
        }
        return (int) (sumAll * (count / size) + remSum);
    }

    private record CaseResult(
        String representation,
        int size,
        int checksum,
        double[] nsPerAccess,
        double minUs
    ) {}

    private static CaseResult measureBoxedFfi(
        Integer[] boxed, int size, int accesses, int batches, int start, int expected
    ) {
        for (int w = 0; w < 3; w++) {
            int res = boxedReadsFfi(boxed, size, accesses, start);
            sink = res;
            if (res != expected) {
                throw new IllegalStateException("warmup checksum mismatch: got " + res + ", expected " + expected);
            }
        }
        double[] ns = new double[batches];
        double minUs = Double.POSITIVE_INFINITY;
        int last = 0;
        for (int b = 0; b < batches; b++) {
            long t0 = System.nanoTime();
            int res = boxedReadsFfi(boxed, size, accesses, start);
            long dt = System.nanoTime() - t0;
            sink = res;
            last = res;
            if (res != expected || dt <= 0) {
                throw new IllegalStateException("checksum mismatch or zero elapsed: got " + res + ", expected " + expected);
            }
            ns[b] = (double) dt / accesses;
            double us = dt / 1000.0;
            if (us < minUs) {
                minUs = us;
            }
        }
        return new CaseResult("boxed", size, last, ns, minUs);
    }

    private static CaseResult measureNative(
        int[] nativeArr, int size, int accesses, int batches, int start, int expected, boolean imperative
    ) {
        for (int w = 0; w < 3; w++) {
            int res = imperative
                ? nativeReadsFficc(nativeArr, size, accesses, start)
                : nativeReadsFfi(nativeArr, size, accesses, start);
            sink = res;
            if (res != expected) {
                throw new IllegalStateException("warmup checksum mismatch: got " + res + ", expected " + expected);
            }
        }
        double[] ns = new double[batches];
        double minUs = Double.POSITIVE_INFINITY;
        int last = 0;
        for (int b = 0; b < batches; b++) {
            long t0 = System.nanoTime();
            int res = imperative
                ? nativeReadsFficc(nativeArr, size, accesses, start)
                : nativeReadsFfi(nativeArr, size, accesses, start);
            long dt = System.nanoTime() - t0;
            sink = res;
            last = res;
            if (res != expected || dt <= 0) {
                throw new IllegalStateException("checksum mismatch or zero elapsed: got " + res + ", expected " + expected);
            }
            ns[b] = (double) dt / accesses;
            double us = dt / 1000.0;
            if (us < minUs) {
                minUs = us;
            }
        }
        return new CaseResult("native", size, last, ns, minUs);
    }

    private static void appendCaseJson(StringBuilder sb, CaseResult c, int accesses, int seed) {
        sb.append("{\"representation\":\"").append(c.representation())
            .append("\",\"size\":").append(c.size())
            .append(",\"accesses\":").append(accesses)
            .append(",\"seed\":").append(seed)
            .append(",\"warmups\":3,\"checksum\":").append(c.checksum())
            .append(",\"min_us\":").append(String.format(Locale.US, "%.6f", c.minUs()))
            .append(",\"ns_per_access\":[");
        double[] arr = c.nsPerAccess();
        for (int i = 0; i < arr.length; i++) {
            if (i > 0) sb.append(',');
            sb.append(String.format(Locale.US, "%.6f", arr[i]));
        }
        sb.append("]}");
    }

    public static void main(String[] args) {
        String mode = args.length > 0 ? args[0] : "ffi";
        int accesses = args.length > 1 ? Integer.parseInt(args[1]) : (1 << 23);
        int batches = args.length > 2 ? Integer.parseInt(args[2]) : 10;
        int seed = args.length > 3 ? Integer.parseInt(args[3]) : 5;

        if ((!"ffi".equals(mode) && !"fficc".equals(mode))
                || accesses < 16384 || accesses > (1 << 23)
                || batches < 3 || seed < 0 || seed > 1000) {
            System.err.println("invalid mode, accesses, batches or seed");
            System.exit(1);
        }

        boolean imperative = "fficc".equals(mode);
        CaseResult[] results = new CaseResult[imperative ? SIZES.length : SIZES.length * 2];
        int slot = 0;
        double boxed16384Us = 0.0;
        double native16384Us = 0.0;

        for (int size : SIZES) {
            int[] nativeArr = new int[size];
            Integer[] boxedArr = new Integer[size];
            for (int i = 0; i < size; i++) {
                int v = ((i * 17 + seed * 31) % 251) + 1;
                nativeArr[i] = v;
                boxedArr[i] = v;
            }
            int start = seed % size;
            int expected = oracle(nativeArr, size, accesses, start);

            CaseResult nat = measureNative(nativeArr, size, accesses, batches, start, expected, imperative);
            results[slot++] = nat;
            if (size == 16384) {
                native16384Us = nat.minUs();
            }

            if (!imperative) {
                CaseResult box = measureBoxedFfi(boxedArr, size, accesses, batches, start, expected);
                results[slot++] = box;
                if (size == 16384) {
                    boxed16384Us = box.minUs();
                }
            } else if (size == 16384) {
                boxed16384Us = nat.minUs();
            }
        }

        StringBuilder sb = new StringBuilder(2048);
        sb.append("{\"runtime\":\"java-").append(mode)
            .append("\",\"mode\":\"").append(mode)
            .append("\",\"accesses\":").append(accesses)
            .append(",\"batches\":").append(batches)
            .append(",\"seed\":").append(seed)
            .append(",\"boxed_16384_us\":").append(String.format(Locale.US, "%.6f", boxed16384Us))
            .append(",\"native_16384_us\":").append(String.format(Locale.US, "%.6f", native16384Us))
            .append(",\"ns_per_access_16384\":").append(String.format(Locale.US, "%.6f", (boxed16384Us * 1000.0) / accesses))
            .append(",\"java\":\"").append(System.getProperty("java.version"))
            .append("\",\"cases\":[");
        for (int i = 0; i < results.length; i++) {
            if (i > 0) sb.append(',');
            appendCaseJson(sb, results[i], accesses, seed);
        }
        sb.append("]}");
        System.out.println(sb.toString());
    }
}
