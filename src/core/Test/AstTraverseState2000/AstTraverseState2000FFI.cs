using System;
using System.Linq;

namespace Test.AstTraverseState2000FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private abstract record Node;
    private sealed record SLit(int Value) : Node;
    private sealed record SVar(int Var) : Node;
    private sealed record SApp(Node Fn, Node[] Args) : Node;
    private sealed record SLet(int Var, Node Rhs, Node Body) : Node;
    private sealed record SBranch((Node Cond, Node Body)[] Pairs, Node Fallback) : Node;

    private static Node BuildNode(int n, int seed)
    {
        if (n <= 1)
        {
            return (seed % 2 == 0) ? new SLit(seed % 19) : new SVar(seed % 31);
        }

        switch (seed % 3)
        {
            case 0:
            {
                int k = n - 1;
                int a = k / 3;
                int b = (k - a) / 2;
                int c = k - a - b;
                return new SApp(
                    BuildNode(a, (seed * 3 + 1) % Mod),
                    new[]
                    {
                        BuildNode(b, (seed * 5 + 2) % Mod),
                        BuildNode(c, (seed * 7 + 3) % Mod)
                    });
            }
            case 1:
            {
                int leftN = (n - 1) / 2;
                int rightN = n - 1 - leftN;
                return new SLet(
                    seed % 97,
                    BuildNode(leftN, (seed * 11 + 5) % Mod),
                    BuildNode(rightN, (seed * 13 + 7) % Mod));
            }
            default:
            {
                int k = n - 1;
                int a = k / 3;
                int b = (k - a) / 2;
                int c = k - a - b;
                return new SBranch(
                    new[]
                    {
                        (BuildNode(a, (seed * 17 + 1) % Mod), BuildNode(b, (seed * 19 + 2) % Mod))
                    },
                    BuildNode(c, (seed * 23 + 3) % Mod));
            }
        }
    }

    private static (Node Out, int State) Rewrite(Node node, int st)
    {
        switch (node)
        {
            case SLit lit:
                return (new SLit(lit.Value), st);
            case SVar v:
                return (new SVar(v.Var), st);
            case SApp app:
            {
                (Node fnOut, int st1) = Rewrite(app.Fn, st);
                var argsOut = new Node[app.Args.Length];
                for (int i = 0; i < app.Args.Length; i++)
                {
                    (argsOut[i], st1) = Rewrite(app.Args[i], st1);
                }
                return (new SApp(fnOut, argsOut), st1);
            }
            case SLet letNode:
            {
                (Node rhsOut, int st1) = Rewrite(letNode.Rhs, st);
                (Node bodyOut, int st2) = Rewrite(letNode.Body, st1);
                return (new SLet(letNode.Var + st2, rhsOut, bodyOut), st2 + 1);
            }
            case SBranch br:
            {
                int st1 = st;
                var pairsOut = new (Node Cond, Node Body)[br.Pairs.Length];
                for (int i = 0; i < br.Pairs.Length; i++)
                {
                    (Node cOut, int st2) = Rewrite(br.Pairs[i].Cond, st1);
                    (Node bOut, int st3) = Rewrite(br.Pairs[i].Body, st2);
                    pairsOut[i] = (cOut, bOut);
                    st1 = st3;
                }
                (Node fbOut, int stEnd) = Rewrite(br.Fallback, st1);
                return (new SBranch(pairsOut, fbOut), stEnd);
            }
            default:
                return (node, st);
        }
    }

    private static int HashNode(Node node) => node switch
    {
        SLit lit => (lit.Value * 3 + 1) % Mod,
        SVar v => (v.Var * 5 + 2) % Mod,
        SApp app => app.Args.Aggregate(
            HashNode(app.Fn) * 7 + 3,
            (acc, a) => (acc * 31 + HashNode(a)) % Mod),
        SLet letNode => (letNode.Var * 11 + HashNode(letNode.Rhs) * 13 + HashNode(letNode.Body) * 17 + 5) % Mod,
        SBranch br => br.Pairs.Aggregate(
            HashNode(br.Fallback) + 7,
            (acc, p) => (acc * 29 + HashNode(p.Cond) * 19 + HashNode(p.Body) * 23) % Mod),
        _ => 0
    };

    public static Func<object, object> MakeAction(int size)
    {
        Node tree = BuildNode(size, 17);
        return countObj =>
        {
            int count = (int)countObj;
            if (count <= 0)
            {
                return 0;
            }
            (Node rewritten, _) = Rewrite(tree, 1);
            return HashNode(rewritten);
        };
    }
}
