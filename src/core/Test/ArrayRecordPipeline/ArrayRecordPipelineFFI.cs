using System;
using System.Linq;

namespace Test.ArrayRecordPipelineFFI;

public static class FFI
{
    private readonly record struct Cell(bool Active, double Energy, int Tag);
    private readonly record struct Particle(double W, double X, double Y, double Z);

    private static readonly double[] StepWeights = { 0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875, 1.0 };
    private static readonly int[] TagOffsets = { 3, 7, 11, 13, 17, 19, 23, 29 };
    private static readonly int[] Indices = Enumerable.Range(0, 24).ToArray();

    private static double Wrap16(double v)
    {
        if (v >= 16.0) return Wrap16(v - 32.0);
        if (v < -16.0) return Wrap16(v + 32.0);
        return v;
    }

    private static Cell[] InitCells(int seed) =>
        Indices.Select(i =>
        {
            double w = StepWeights[(i * 5 + seed) & 7];
            return new Cell(
                ((i + seed) & 1) == 0,
                Wrap16(w + (((i + seed) & 2) == 0 ? 1.0 : -0.5)),
                (i * 13 + seed * 7) & 255);
        }).ToArray();

    private static Particle[] InitParticles(int seed) =>
        Indices.Select(i =>
        {
            double w0 = StepWeights[(i + seed) & 7];
            double w1 = StepWeights[(i * 3 + seed) & 7];
            return new Particle(
                Wrap16(w0 + 0.5),
                Wrap16(w1 - 0.75),
                Wrap16(w0 - w1),
                Wrap16(w0 + w1 - 0.25));
        }).ToArray();

    private static Cell[] StepCells(int round, Cell[] cells) =>
        Indices.Select(i =>
        {
            Cell c = cells[i];
            Cell prev = cells[(i + 23) % 24];
            Cell next = cells[(i + 1) % 24];
            double w = StepWeights[(i + round) & 7];
            int off = TagOffsets[(i * 3 + round) & 7];
            double delta = c.Active
                ? (w + prev.Energy - next.Energy)
                : (next.Energy - prev.Energy - w);
            double eNext = Wrap16(c.Energy + delta);
            int tNext = (c.Tag ^ (prev.Tag + next.Tag + off)) & 1023;
            bool actNext = (tNext & 1) == 0 || (c.Active != next.Active);
            return new Cell(actNext, eNext, tNext);
        }).ToArray();

    private static Particle[] StepParticles(int round, Cell[] cells, Particle[] parts) =>
        Indices.Select(i =>
        {
            Particle p = parts[i];
            Cell c = cells[i];
            Particle nbr = parts[(i + 5) % 24];
            double bias = c.Active ? 0.25 : -0.125;
            double s = StepWeights[(c.Tag + round) & 7];
            return new Particle(
                Wrap16(p.W + c.Energy - nbr.Z + bias),
                Wrap16(p.X + nbr.W - p.Y + s),
                Wrap16(p.Y + nbr.X - p.Z - bias),
                Wrap16(p.Z + nbr.Y - p.W + c.Energy));
        }).ToArray();

    private static T[] UpdateAt<T>(T[] arr, int index, T value)
    {
        var copy = new T[arr.Length];
        Array.Copy(arr, copy, arr.Length);
        copy[index] = value;
        return copy;
    }

    private static (Cell[] Cells, Particle[] Parts) RunRound((Cell[] Cells, Particle[] Parts) state, int round)
    {
        Cell[] c1 = StepCells(round, state.Cells);
        int pivot = (round * 7) % 24;
        Cell pc = c1[pivot];
        Cell[] c2 = UpdateAt(c1, pivot, new Cell(
            !pc.Active,
            Wrap16(pc.Energy + 0.375),
            unchecked(pc.Tag ^ (round * 17))));

        Particle[] p1 = StepParticles(round, c2, state.Parts);
        Particle pp = p1[pivot];
        Particle[] p2 = UpdateAt(p1, pivot, new Particle(
            Wrap16(pp.W + 0.5),
            Wrap16(pp.X - 0.25),
            Wrap16(pp.Y + 0.125),
            Wrap16(pp.Z - 0.375)));

        return (c2, p2);
    }

    private static int Checksum(Cell[] cells, Particle[] parts)
    {
        int cHash = cells.Aggregate(0, (acc, c) =>
        {
            int e8 = (int)Math.Floor(c.Energy * 8.0);
            int b = c.Active ? 1 : 0;
            return unchecked((acc * 31 + c.Tag * 17 + e8 * 7 + b) ^ (c.Tag * 131 + e8));
        });

        return parts.Aggregate(cHash, (acc, p) =>
        {
            int q = unchecked(
                (int)Math.Floor(p.W * 8.0) * 3 +
                (int)Math.Floor(p.X * 8.0) * 5 +
                (int)Math.Floor(p.Y * 8.0) * 7 +
                (int)Math.Floor(p.Z * 8.0) * 11);
            return unchecked((acc * 37 + q) ^ (q * 19 + 1));
        });
    }

    public static Func<object, object> MakeAction(int seed)
    {
        int seedVal = seed;

        return roundsObj =>
        {
            int rounds = (int)roundsObj;
            int n = rounds > 0 ? rounds : 0;
            Cell[] cells0 = InitCells(seedVal);
            Particle[] parts0 = InitParticles(seedVal);
            var (finalCells, finalParts) = Enumerable.Range(0, n).Aggregate((cells0, parts0), RunRound);
            return Checksum(finalCells, finalParts);
        };
    }
}
