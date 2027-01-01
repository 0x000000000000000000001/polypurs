package ffi.Test.ArrayRecordPipeline;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (immutable records and lists); fixtures are prepared in makeAction.
public final class ArrayRecordPipelineFFIFfi {
    private ArrayRecordPipelineFFIFfi() {}

    private static final double[] STEP_WEIGHTS = {0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875, 1.0};
    private static final int[] TAG_OFFSETS = {3, 7, 11, 13, 17, 19, 23, 29};

    private record Cell(boolean active, double energy, int tag) {}
    private record Particle(double w, double x, double y, double z) {}
    private record PipelineState(List<Cell> cells, List<Particle> parts) {}

    private static double wrap16(double v) {
        double cur = v;
        while (cur >= 16.0) {
            cur -= 32.0;
        }
        while (cur < -16.0) {
            cur += 32.0;
        }
        return cur;
    }

    private static List<Cell> initCells(int seed) {
        return IntStream.range(0, 24)
            .mapToObj(i -> {
                double w = STEP_WEIGHTS[(i * 5 + seed) & 7];
                double energy = wrap16(w + (((i + seed) & 2) == 0 ? 1.0 : -0.5));
                return new Cell(
                    ((i + seed) & 1) == 0,
                    energy,
                    (i * 13 + seed * 7) & 255
                );
            })
            .toList();
    }

    private static List<Particle> initParticles(int seed) {
        return IntStream.range(0, 24)
            .mapToObj(i -> {
                double w0 = STEP_WEIGHTS[(i + seed) & 7];
                double w1 = STEP_WEIGHTS[(i * 3 + seed) & 7];
                return new Particle(
                    wrap16(w0 + 0.5),
                    wrap16(w1 - 0.75),
                    wrap16(w0 - w1),
                    wrap16(w0 + w1 - 0.25)
                );
            })
            .toList();
    }

    private static List<Cell> stepCells(int round, List<Cell> cells) {
        return IntStream.range(0, 24)
            .mapToObj(i -> {
                Cell c = cells.get(i);
                Cell prev = cells.get((i + 23) % 24);
                Cell next = cells.get((i + 1) % 24);
                double w = STEP_WEIGHTS[(i + round) & 7];
                int off = TAG_OFFSETS[(i * 3 + round) & 7];
                double delta = c.active()
                    ? (w + prev.energy() - next.energy())
                    : (next.energy() - prev.energy() - w);
                double eNext = wrap16(c.energy() + delta);
                int tNext = (c.tag() ^ (prev.tag() + next.tag() + off)) & 1023;
                boolean actNext = ((tNext & 1) == 0) || (c.active() != next.active());
                return new Cell(actNext, eNext, tNext);
            })
            .toList();
    }

    private static List<Particle> stepParticles(int round, List<Cell> cells, List<Particle> parts) {
        return IntStream.range(0, 24)
            .mapToObj(i -> {
                Particle p = parts.get(i);
                Cell c = cells.get(i);
                Particle nbr = parts.get((i + 5) % 24);
                double bias = c.active() ? 0.25 : -0.125;
                double s = STEP_WEIGHTS[(c.tag() + round) & 7];
                return new Particle(
                    wrap16(p.w() + c.energy() - nbr.z() + bias),
                    wrap16(p.x() + nbr.w() - p.y() + s),
                    wrap16(p.y() + nbr.x() - p.z() - bias),
                    wrap16(p.z() + nbr.y() - p.w() + c.energy())
                );
            })
            .toList();
    }

    private static <T> List<T> updateAt(List<T> xs, int idx, T val) {
        List<T> copy = new ArrayList<>(xs);
        copy.set(idx, val);
        return List.copyOf(copy);
    }

    private static PipelineState runRound(PipelineState state, int r) {
        List<Cell> c1 = stepCells(r, state.cells());
        int pivot = Math.floorMod(r * 7, 24);
        Cell pc = c1.get(pivot);
        List<Cell> c2 = updateAt(
            c1,
            pivot,
            new Cell(!pc.active(), wrap16(pc.energy() + 0.375), pc.tag() ^ (r * 17))
        );
        List<Particle> p1 = stepParticles(r, c2, state.parts());
        Particle pp = p1.get(pivot);
        List<Particle> p2 = updateAt(
            p1,
            pivot,
            new Particle(
                wrap16(pp.w() + 0.5),
                wrap16(pp.x() - 0.25),
                wrap16(pp.y() + 0.125),
                wrap16(pp.z() - 0.375)
            )
        );
        return new PipelineState(c2, p2);
    }

    private static int checksum(List<Cell> cells, List<Particle> parts) {
        int cHash = 0;
        for (Cell c : cells) {
            int e8 = (int) Math.floor(c.energy() * 8.0);
            int b = c.active() ? 1 : 0;
            cHash = (cHash * 31 + c.tag() * 17 + e8 * 7 + b) ^ (c.tag() * 131 + e8);
        }
        int pHash = cHash;
        for (Particle p : parts) {
            int q = (int) Math.floor(p.w() * 8.0) * 3
                + (int) Math.floor(p.x() * 8.0) * 5
                + (int) Math.floor(p.y() * 8.0) * 7
                + (int) Math.floor(p.z() * 8.0) * 11;
            pHash = (pHash * 37 + q) ^ (q * 19 + 1);
        }
        return pHash;
    }

    public static Function<Object, Object> makeAction(int seed) {
        return arg -> {
            int rounds = ((Integer) arg).intValue();
            PipelineState st = new PipelineState(initCells(seed), initParticles(seed));
            for (int r = 0; r < rounds; r++) {
                st = runRound(st, r);
            }
            return checksum(st.cells(), st.parts());
        };
    }
}
