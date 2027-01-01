import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.TreeMap;
import java.util.function.Function;
import java.util.zip.GZIPInputStream;

/**
 * FP-style (ffi) and imperative (fficc) Java FFI benchmarks for the JSON to Typed AST diagnostic.
 * Usage: java JavaTast <ffi|fficc>
 * Reads DIAG_CORPUS or defaults to test/fixtures/json-typed-ast/tast-corpus.json.gz.
 */
public final class JavaTast {
    private static volatile Object diagnosticSink;

    // -------------------------------------------------------------------------
    // Shared immutable primitives for both FP and canonical fingerprinting
    // -------------------------------------------------------------------------
    private record SourcePos(int line, int column) {}
    private record SourceSpan(String path, SourcePos start, SourcePos end) {}
    private static final SourceSpan EMPTY_SPAN = new SourceSpan("<internal>", new SourcePos(0, 0), new SourcePos(0, 0));

    private record SourceBindingId(String modName, int id) {}
    private record BindingUsage(SourceBindingId binding, Optional<Integer> maxUses, Optional<Boolean> esc) {}
    private record VariableUse(SourceBindingId binding, Optional<Boolean> lastLocalUse) {}
    private record SourceUsage(Optional<BindingUsage> bu, Optional<VariableUse> vu) {}

    private sealed interface Meta permits MetaCtor, MetaTag {}
    private record MetaCtor(String ctorType, List<String> ids) implements Meta {}
    private record MetaTag(String kind) implements Meta {}

    private record Ann(SourceSpan span, Optional<Meta> meta, Optional<ExprType> type, Optional<SourceUsage> usage) {}

    private sealed interface ExprType permits
        TPrim, TTypeVar, TTypeLevelString, TArray, TAdt, TTypeApp, TFunc, TRow, TRecord, TForAll, TTypeLam, TConstrained {}
    private record TPrim(String kind) implements ExprType {}
    private record TTypeVar(String name) implements ExprType {}
    private record TTypeLevelString(String value) implements ExprType {}
    private record TArray(ExprType element) implements ExprType {}
    private record TAdt(String name, List<String> fqn, List<ExprType> args) implements ExprType {}
    private record TTypeApp(ExprType base, List<ExprType> args) implements ExprType {}
    private record TFunc(List<ExprType> args, ExprType ret) implements ExprType {}
    private record TRowField(String label, ExprType type) {}
    private record TRow(List<TRowField> fields, Optional<ExprType> tail) implements ExprType {}
    private record TRecord(ExprType row) implements ExprType {}
    private record TForAll(List<String> vars, ExprType body) implements ExprType {}
    private record TTypeLam(List<String> vars, ExprType body) implements ExprType {}
    private record TConstraint(List<String> fqn, List<ExprType> args) {}
    private record TConstrained(List<TConstraint> constraints, ExprType body) implements ExprType {}

    private static final ExprType T_INT = new TPrim("Int");
    private static final ExprType T_NUMBER = new TPrim("Number");
    private static final ExprType T_STRING = new TPrim("String");
    private static final ExprType T_CHAR = new TPrim("Char");
    private static final ExprType T_BOOLEAN = new TPrim("Boolean");
    private static final ExprType T_UNIT = new TPrim("Unit");
    private static final ExprType T_ANY = new TPrim("Any");

    private static ExprType primType(String kind) {
        return switch (kind) {
            case "Int" -> T_INT;
            case "Number" -> T_NUMBER;
            case "String" -> T_STRING;
            case "Char" -> T_CHAR;
            case "Boolean" -> T_BOOLEAN;
            case "Unit" -> T_UNIT;
            case "Any" -> T_ANY;
            default -> throw new IllegalArgumentException("Bad primitive type: " + kind);
        };
    }

    // -------------------------------------------------------------------------
    // FP-style (ffi) AST ADTs & JsonVal DOM
    // -------------------------------------------------------------------------
    private sealed interface JsonVal permits JNull, JBool, JNum, JStr, JArr, JObj {}
    private record JNull() implements JsonVal { static final JNull INSTANCE = new JNull(); }
    private record JBool(boolean value) implements JsonVal {
        static final JBool TRUE = new JBool(true);
        static final JBool FALSE = new JBool(false);
    }
    private record JNum(double value) implements JsonVal {}
    private record JStr(String value) implements JsonVal {}
    private record JArr(List<JsonVal> items) implements JsonVal {}
    private record JObj(Map<String, JsonVal> fields) implements JsonVal {}

    private record Qualified(Optional<String> mod, String id) {}
    private record Prop<T>(String key, T value) {}

    private sealed interface Literal<T> permits LitInt, LitNumber, LitString, LitChar, LitBoolean, LitArray, LitRecord {}
    private record LitInt<T>(int value) implements Literal<T> {}
    private record LitNumber<T>(double value) implements Literal<T> {}
    private record LitString<T>(String value) implements Literal<T> {}
    private record LitChar<T>(String value) implements Literal<T> {}
    private record LitBoolean<T>(boolean value) implements Literal<T> {}
    private record LitArray<T>(List<T> value) implements Literal<T> {}
    private record LitRecord<T>(List<Prop<T>> value) implements Literal<T> {}

    private sealed interface Binder permits BinderNull, BinderVar, BinderNamed, BinderLit, BinderConstructor {}
    private record BinderNull(Ann ann) implements Binder {}
    private record BinderVar(Ann ann, String id) implements Binder {}
    private record BinderNamed(Ann ann, String id, Binder binder) implements Binder {}
    private record BinderLit(Ann ann, Literal<Binder> lit) implements Binder {}
    private record BinderConstructor(Ann ann, Qualified ty, Qualified ct, List<Binder> binders) implements Binder {}

    private record Guard(Expr cond, Expr expr) {}
    private sealed interface CaseGuard permits Unconditional, Guarded {}
    private record Unconditional(Expr expr) implements CaseGuard {}
    private record Guarded(List<Guard> guards) implements CaseGuard {}
    private record CaseAlternative(List<Binder> binders, CaseGuard guard) {}

    private sealed interface Expr permits
        ExprVar, ExprLit, ExprConstructor, ExprAccessor, ExprUpdate, ExprAbs, ExprApp, ExprCase, ExprLet, ExprTypeApp {}
    private record ExprVar(Ann ann, Qualified val) implements Expr {}
    private record ExprLit(Ann ann, Literal<Expr> lit) implements Expr {}
    private record ExprConstructor(Ann ann, String ty, String ct, List<String> fields) implements Expr {}
    private record ExprAccessor(Ann ann, Expr expr, String field) implements Expr {}
    private record ExprUpdate(Ann ann, Expr expr, List<Prop<Expr>> updates) implements Expr {}
    private record ExprAbs(Ann ann, String arg, Expr body) implements Expr {}
    private record ExprApp(Ann ann, Expr fn, Expr arg) implements Expr {}
    private record ExprCase(Ann ann, List<Expr> exprs, List<CaseAlternative> alts) implements Expr {}
    private record ExprLet(Ann ann, List<Bind> binds, Expr expr) implements Expr {}
    private record ExprTypeApp(Ann ann, Expr expr, ExprType type) implements Expr {}

    private record Binding(Ann ann, String id, Expr expr) {}
    private sealed interface Bind permits NonRec, Rec {}
    private record NonRec(Binding binding) implements Bind {}
    private record Rec(List<Binding> bindings) implements Bind {}

    private record Import(Ann ann, String mod) {}
    private record ReExport(String mod, String id) {}
    private record DataConstructor(String name, List<ExprType> fields) {}
    private record DataDecl(String name, List<String> vars, List<DataConstructor> ctors) {}
    private record ClassMethod(String name, ExprType type) {}
    private record ClassDecl(String name, List<String> vars, List<TConstraint> superclasses, List<ClassMethod> methods) {}
    private record ForeignEntry(String ident, Optional<ExprType> type) {}
    private record Comment(String kind, String value) {}

    private record FpModule(
        String name,
        String path,
        SourceSpan span,
        List<Import> imports,
        List<String> exports,
        List<ReExport> reExports,
        List<DataDecl> dataDecls,
        List<ClassDecl> classDecls,
        List<Bind> decls,
        List<ForeignEntry> foreign,
        List<Comment> comments
    ) {}

    // -------------------------------------------------------------------------
    // Shared TypeRef & TypeTable fixed-point resolution
    // -------------------------------------------------------------------------
    private sealed interface TypeRef permits
        RefStatic, RefAdt, RefTypeApp, RefFunc, RefArray, RefRecord, RefRow, RefForAll, RefTypeLam, RefConstrained {}
    private record RefStatic(ExprType value) implements TypeRef {}
    private record RefAdt(String name, List<String> fqn, int[] args) implements TypeRef {}
    private record RefTypeApp(int ctor, int[] args) implements TypeRef {}
    private record RefFunc(int[] args, int ret) implements TypeRef {}
    private record RefArray(int el) implements TypeRef {}
    private record RefRecord(int row) implements TypeRef {}
    private record RefRowField(String label, int typeId) {}
    private record RefRow(List<RefRowField> fields, int tail) implements TypeRef {}
    private record RefForAll(List<String> vars, int body) implements TypeRef {}
    private record RefTypeLam(List<String> vars, int body) implements TypeRef {}
    private record RefConstraint(List<String> fqn, int[] args) {}
    private record RefConstrained(List<RefConstraint> cs, int body) implements TypeRef {}

    private static ExprType[] settleTypeTable(TypeRef[] refs) {
        int n = refs.length;
        ExprType[] res = new ExprType[n];
        int[] pending = new int[n];
        for (int i = 0; i < n; i++) pending[i] = i;
        int pendLen = n;
        int[] nextPending = new int[n];

        while (true) {
            boolean progress = true;
            while (progress && pendLen > 0) {
                int nextLen = 0;
                for (int k = 0; k < pendLen; k++) {
                    int ix = pending[k];
                    ExprType v = resolveOne(res, refs[ix], false);
                    if (v != null) {
                        res[ix] = v;
                    } else {
                        nextPending[nextLen++] = ix;
                    }
                }
                progress = nextLen < pendLen;
                int[] tmp = pending;
                pending = nextPending;
                nextPending = tmp;
                pendLen = nextLen;
            }
            if (pendLen == 0) break;
            int ix = pending[0];
            System.arraycopy(pending, 1, pending, 0, pendLen - 1);
            pendLen--;
            res[ix] = resolveOne(res, refs[ix], true);
        }
        return res;
    }

    private static ExprType getTypeId(ExprType[] res, int idx, boolean force) {
        ExprType v = (idx >= 0 && idx < res.length) ? res[idx] : null;
        if (v != null) return v;
        return force ? T_ANY : null;
    }

    private static List<ExprType> getTypeArgs(ExprType[] res, int[] ids, boolean force) {
        ExprType[] out = new ExprType[ids.length];
        for (int i = 0; i < ids.length; i++) {
            ExprType v = getTypeId(res, ids[i], force);
            if (v == null) return null;
            out[i] = v;
        }
        return Arrays.asList(out);
    }

    private static ExprType resolveOne(ExprType[] res, TypeRef ref, boolean force) {
        if (ref instanceof RefStatic s) {
            return s.value();
        }
        if (ref instanceof RefAdt a) {
            List<ExprType> args = getTypeArgs(res, a.args(), force);
            return args != null ? new TAdt(a.name(), a.fqn(), args) : null;
        }
        if (ref instanceof RefTypeApp ta) {
            ExprType c = getTypeId(res, ta.ctor(), force);
            if (c == null) return null;
            List<ExprType> args = getTypeArgs(res, ta.args(), force);
            return args != null ? new TTypeApp(c, args) : null;
        }
        if (ref instanceof RefFunc fn) {
            List<ExprType> args = getTypeArgs(res, fn.args(), force);
            if (args == null) return null;
            ExprType ret = getTypeId(res, fn.ret(), force);
            return ret != null ? new TFunc(args, ret) : null;
        }
        if (ref instanceof RefArray ar) {
            ExprType el = getTypeId(res, ar.el(), force);
            return el != null ? new TArray(el) : null;
        }
        if (ref instanceof RefRecord rc) {
            ExprType row = getTypeId(res, rc.row(), force);
            return row != null ? new TRecord(row) : null;
        }
        if (ref instanceof RefRow rw) {
            List<RefRowField> rfs = rw.fields();
            List<TRowField> out = new ArrayList<>(rfs.size());
            for (int i = 0; i < rfs.size(); i++) {
                RefRowField rf = rfs.get(i);
                ExprType t = getTypeId(res, rf.typeId(), force);
                if (t == null) return null;
                out.add(new TRowField(rf.label(), t));
            }
            if (rw.tail() < 0) {
                return new TRow(out, Optional.empty());
            }
            ExprType tl = getTypeId(res, rw.tail(), force);
            return tl != null ? new TRow(out, Optional.of(tl)) : null;
        }
        if (ref instanceof RefForAll fa) {
            ExprType body = getTypeId(res, fa.body(), force);
            return body != null ? new TForAll(fa.vars(), body) : null;
        }
        if (ref instanceof RefTypeLam tl) {
            ExprType body = getTypeId(res, tl.body(), force);
            return body != null ? new TTypeLam(tl.vars(), body) : null;
        }
        if (ref instanceof RefConstrained ct) {
            List<RefConstraint> rcs = ct.cs();
            List<TConstraint> cs = new ArrayList<>(rcs.size());
            for (int i = 0; i < rcs.size(); i++) {
                RefConstraint rc = rcs.get(i);
                List<ExprType> args = getTypeArgs(res, rc.args(), force);
                if (args == null) return null;
                cs.add(new TConstraint(rc.fqn(), args));
            }
            ExprType body = getTypeId(res, ct.body(), force);
            return body != null ? new TConstrained(cs, body) : null;
        }
        return null;
    }

    // -------------------------------------------------------------------------
    // FP-style (ffi) TAST decoder
    // -------------------------------------------------------------------------
    private static <A, B> List<B> mapList(List<A> xs, Function<A, B> f) {
        List<B> out = new ArrayList<>(xs.size());
        for (int i = 0; i < xs.size(); i++) {
            out.add(f.apply(xs.get(i)));
        }
        return out;
    }

    private static Map<String, JsonVal> asObj(JsonVal v) {
        return ((JObj) v).fields();
    }

    private static List<JsonVal> asArr(JsonVal v) {
        return ((JArr) v).items();
    }

    private static String asStr(JsonVal v) {
        return ((JStr) v).value();
    }

    private static double asNum(JsonVal v) {
        return ((JNum) v).value();
    }

    private static boolean asBool(JsonVal v) {
        return ((JBool) v).value();
    }

    private static int decodeIntFp(JsonVal v) {
        double d = asNum(v);
        if (!Double.isFinite(d) || Math.floor(d) != d) {
            throw new IllegalArgumentException("Int");
        }
        long lv = (long) d;
        if (lv == 2147483648L) return Integer.MIN_VALUE;
        if (lv < Integer.MIN_VALUE || lv > Integer.MAX_VALUE) {
            throw new IllegalArgumentException("Int");
        }
        return (int) lv;
    }

    private static String decodeStrLitFp(JsonVal v) {
        if (v instanceof JStr s) return s.value();
        if (v instanceof JArr a) {
            List<JsonVal> items = a.items();
            StringBuilder sb = new StringBuilder(items.size());
            for (int i = 0; i < items.size(); i++) {
                sb.append((char) ((int) asNum(items.get(i))));
            }
            return sb.toString();
        }
        throw new IllegalArgumentException("StringLiteral");
    }

    private static List<String> decodeStrListFp(JsonVal v) {
        return mapList(asArr(v), JavaTast::asStr);
    }

    private static int[] decodeIntArrayFp(JsonVal v) {
        List<JsonVal> items = asArr(v);
        int[] out = new int[items.size()];
        for (int i = 0; i < items.size(); i++) {
            out[i] = (int) asNum(items.get(i));
        }
        return out;
    }

    private static String joinDots(List<String> parts) {
        if (parts.size() == 1) return parts.get(0);
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < parts.size(); i++) {
            if (i > 0) sb.append('.');
            sb.append(parts.get(i));
        }
        return sb.toString();
    }

    private static TypeRef parseTypeRefFp(JsonVal j) {
        if (j instanceof JStr s) {
            return new RefStatic(primType(s.value()));
        }
        if (j instanceof JObj o) {
            Map<String, JsonVal> m = o.fields();
            JsonVal typeVal = m.get("type");
            if (typeVal == null && m.containsKey("TypeVar")) {
                return new RefStatic(new TTypeVar(decodeStrLitFp(m.get("TypeVar"))));
            }
            String t = asStr(typeVal);
            return switch (t) {
                case "Int", "Number", "String", "Char", "Boolean", "Unit", "Any" ->
                    new RefStatic(primType(t));
                case "TypeVar" -> new RefStatic(new TTypeVar(decodeStrLitFp(m.get("name"))));
                case "TypeLevelString" -> new RefStatic(new TTypeLevelString(decodeStrLitFp(m.get("value"))));
                case "Adt" -> {
                    List<String> fqn = decodeStrListFp(m.get("fqn"));
                    yield new RefAdt(joinDots(fqn), fqn, decodeIntArrayFp(m.get("args")));
                }
                case "TypeApp" -> new RefTypeApp((int) asNum(m.get("constructor")), decodeIntArrayFp(m.get("args")));
                case "Func" -> new RefFunc(decodeIntArrayFp(m.get("args")), (int) asNum(m.get("ret")));
                case "Array" -> new RefArray((int) asNum(m.get("element")));
                case "Record" -> new RefRecord((int) asNum(m.get("row")));
                case "Row" -> {
                    List<RefRowField> fields = mapList(asArr(m.get("fields")), fj -> {
                        Map<String, JsonVal> fm = asObj(fj);
                        return new RefRowField(decodeStrLitFp(fm.get("label")), (int) asNum(fm.get("type")));
                    });
                    JsonVal tail = m.get("tail");
                    int tailId = (tail == null || tail instanceof JNull) ? -1 : (int) asNum(tail);
                    yield new RefRow(fields, tailId);
                }
                case "ForAll" -> new RefForAll(decodeStrListFp(m.get("vars")), (int) asNum(m.get("body")));
                case "TypeLam" -> new RefTypeLam(decodeStrListFp(m.get("vars")), (int) asNum(m.get("body")));
                case "ConstrainedType" -> {
                    List<RefConstraint> cs = mapList(asArr(m.get("constraints")), cj -> {
                        Map<String, JsonVal> cm = asObj(cj);
                        return new RefConstraint(decodeStrListFp(cm.get("fqn")), decodeIntArrayFp(cm.get("args")));
                    });
                    yield new RefConstrained(cs, (int) asNum(m.get("body")));
                }
                default -> throw new IllegalArgumentException("Bad typeRef: " + t);
            };
        }
        throw new IllegalArgumentException("Bad typeRef");
    }

    private static ExprType[] resolveTypeTableFp(JsonVal rawVal) {
        if (rawVal == null || rawVal instanceof JNull) return new ExprType[0];
        List<JsonVal> raw = asArr(rawVal);
        TypeRef[] refs = new TypeRef[raw.size()];
        for (int i = 0; i < raw.size(); i++) {
            refs[i] = parseTypeRefFp(raw.get(i));
        }
        return settleTypeTable(refs);
    }

    private static Optional<SourceUsage> decodeUsageFp(String modName, Map<String, JsonVal> obj) {
        Optional<BindingUsage> bu = Optional.empty();
        JsonVal uBuVal = obj.get("bindingUsage");
        if (uBuVal != null && !(uBuVal instanceof JNull)) {
            Map<String, JsonVal> uBu = asObj(uBuVal);
            int bid = decodeIntFp(uBu.get("bindingId"));
            Optional<Integer> mu = Optional.empty();
            JsonVal mvVal = uBu.get("maxUses");
            if (mvVal != null && !(mvVal instanceof JNull)) {
                double mv = asNum(mvVal);
                if (!Double.isFinite(mv) || Math.floor(mv) != mv || mv < 0) {
                    throw new IllegalArgumentException("maxUses");
                }
                if (mv <= 2147483647.0) {
                    mu = Optional.of((int) mv);
                }
            }
            Optional<Boolean> esc = Optional.empty();
            JsonVal escVal = uBu.get("hasEscapingUseContext");
            if (escVal != null && !(escVal instanceof JNull)) {
                esc = Optional.of(asBool(escVal));
            }
            bu = Optional.of(new BindingUsage(new SourceBindingId(modName, bid), mu, esc));
        }
        Optional<VariableUse> vu = Optional.empty();
        JsonVal uVuVal = obj.get("variableUse");
        if (uVuVal != null && !(uVuVal instanceof JNull)) {
            Map<String, JsonVal> uVu = asObj(uVuVal);
            int bid = decodeIntFp(uVu.get("bindingId"));
            Optional<Boolean> llu = Optional.empty();
            JsonVal lluVal = uVu.get("lastLocalUse");
            if (lluVal != null && !(lluVal instanceof JNull)) {
                boolean b = asBool(lluVal);
                if (!b) throw new IllegalArgumentException("lastLocalUse");
                llu = Optional.of(Boolean.TRUE);
            }
            vu = Optional.of(new VariableUse(new SourceBindingId(modName, bid), llu));
        }
        if (bu.isEmpty() && vu.isEmpty()) return Optional.empty();
        return Optional.of(new SourceUsage(bu, vu));
    }

    private static Optional<Meta> decodeMetaFp(JsonVal v) {
        if (v == null || v instanceof JNull) return Optional.empty();
        Map<String, JsonVal> m = asObj(v);
        String mt = asStr(m.get("metaType"));
        if ("IsConstructor".equals(mt)) {
            return Optional.of(new MetaCtor(asStr(m.get("constructorType")), decodeStrListFp(m.get("identifiers"))));
        }
        return Optional.of(new MetaTag(mt));
    }

    private static Ann decodeAnnFp(String modName, ExprType[] tt, JsonVal v, boolean withUsage) {
        Map<String, JsonVal> m = asObj(v);
        Optional<Meta> meta = decodeMetaFp(m.get("meta"));
        Optional<ExprType> ty = Optional.empty();
        JsonVal tidVal = m.get("type");
        if (tidVal != null && !(tidVal instanceof JNull)) {
            int tid = (int) asNum(tidVal);
            if (tid >= 0 && tid < tt.length) {
                ty = Optional.of(tt[tid]);
            }
        }
        Optional<SourceUsage> usage = withUsage ? decodeUsageFp(modName, m) : Optional.empty();
        return new Ann(EMPTY_SPAN, meta, ty, usage);
    }

    private static Qualified decodeQualFp(JsonVal v) {
        Map<String, JsonVal> m = asObj(v);
        JsonVal mnVal = m.get("moduleName");
        Optional<String> mod = (mnVal == null || mnVal instanceof JNull)
            ? Optional.empty()
            : Optional.of(joinDots(decodeStrListFp(mnVal)));
        return new Qualified(mod, asStr(m.get("identifier")));
    }

    private static <T> Literal<T> decodeLitFp(JsonVal v, Function<JsonVal, T> dec) {
        Map<String, JsonVal> m = asObj(v);
        String lt = asStr(m.get("literalType"));
        JsonVal val = m.get("value");
        return switch (lt) {
            case "IntLiteral" -> new LitInt<>(decodeIntFp(val));
            case "NumberLiteral" -> new LitNumber<>(asNum(val));
            case "StringLiteral" -> new LitString<>(decodeStrLitFp(val));
            case "CharLiteral" -> new LitChar<>(asStr(val));
            case "BooleanLiteral" -> new LitBoolean<>(asBool(val));
            case "ArrayLiteral" -> new LitArray<>(mapList(asArr(val), dec));
            case "ObjectLiteral" -> new LitRecord<>(mapList(asArr(val), kv -> {
                List<JsonVal> pair = asArr(kv);
                return new Prop<>(decodeStrLitFp(pair.get(0)), dec.apply(pair.get(1)));
            }));
            default -> throw new IllegalArgumentException("Bad literal: " + lt);
        };
    }

    private static Binder decodeBinderFp(String modName, ExprType[] tt, JsonVal v) {
        Map<String, JsonVal> m = asObj(v);
        Ann ann = decodeAnnFp(modName, tt, m.get("annotation"), true);
        String bt = asStr(m.get("binderType"));
        return switch (bt) {
            case "NullBinder" -> new BinderNull(ann);
            case "VarBinder" -> new BinderVar(ann, asStr(m.get("identifier")));
            case "LiteralBinder" -> new BinderLit(ann, decodeLitFp(m.get("literal"), child -> decodeBinderFp(modName, tt, child)));
            case "ConstructorBinder" -> {
                JsonVal ctVal = m.get("name");
                if (ctVal == null || ctVal instanceof JNull) ctVal = m.get("constructorName");
                yield new BinderConstructor(
                    ann,
                    decodeQualFp(m.get("typeName")),
                    decodeQualFp(ctVal),
                    mapList(asArr(m.get("binders")), child -> decodeBinderFp(modName, tt, child))
                );
            }
            case "NamedBinder" -> new BinderNamed(ann, asStr(m.get("identifier")), decodeBinderFp(modName, tt, m.get("binder")));
            default -> throw new IllegalArgumentException("Bad binder: " + bt);
        };
    }

    private static Expr decodeExprFp(String modName, ExprType[] tt, JsonVal v) {
        Map<String, JsonVal> m = asObj(v);
        Ann ann = decodeAnnFp(modName, tt, m.get("annotation"), true);
        String et = asStr(m.get("type"));
        return switch (et) {
            case "Var" -> new ExprVar(ann, decodeQualFp(m.get("value")));
            case "Literal" -> new ExprLit(ann, decodeLitFp(m.get("value"), child -> decodeExprFp(modName, tt, child)));
            case "Constructor" -> {
                JsonVal fsVal = m.get("fields");
                if (fsVal == null || fsVal instanceof JNull) fsVal = m.get("fieldNames");
                JsonVal ctVal = m.get("name");
                if (ctVal == null || ctVal instanceof JNull) ctVal = m.get("constructorName");
                yield new ExprConstructor(ann, asStr(m.get("typeName")), asStr(ctVal), mapList(asArr(fsVal), JavaTast::decodeStrLitFp));
            }
            case "Accessor" -> new ExprAccessor(ann, decodeExprFp(modName, tt, m.get("expression")), decodeStrLitFp(m.get("fieldName")));
            case "ObjectUpdate" -> new ExprUpdate(
                ann,
                decodeExprFp(modName, tt, m.get("expression")),
                mapList(asArr(m.get("updates")), kv -> {
                    List<JsonVal> pair = asArr(kv);
                    return new Prop<>(decodeStrLitFp(pair.get(0)), decodeExprFp(modName, tt, pair.get(1)));
                })
            );
            case "Abs" -> new ExprAbs(ann, asStr(m.get("argument")), decodeExprFp(modName, tt, m.get("body")));
            case "App" -> new ExprApp(ann, decodeExprFp(modName, tt, m.get("abstraction")), decodeExprFp(modName, tt, m.get("argument")));
            case "TypeApp" -> new ExprTypeApp(ann, decodeExprFp(modName, tt, m.get("expression")), tt[(int) asNum(m.get("typeArgument"))]);
            case "Case" -> new ExprCase(
                ann,
                mapList(asArr(m.get("caseExpressions")), ce -> decodeExprFp(modName, tt, ce)),
                mapList(asArr(m.get("caseAlternatives")), altVal -> {
                    Map<String, JsonVal> am = asObj(altVal);
                    List<Binder> bs = mapList(asArr(am.get("binders")), bd -> decodeBinderFp(modName, tt, bd));
                    JsonVal guardedVal = am.get("isGuarded");
                    boolean isGuarded = guardedVal instanceof JBool b && b.value();
                    CaseGuard cg = isGuarded
                        ? new Guarded(mapList(asArr(am.get("expressions")), gVal -> {
                            Map<String, JsonVal> gm = asObj(gVal);
                            return new Guard(decodeExprFp(modName, tt, gm.get("guard")), decodeExprFp(modName, tt, gm.get("expression")));
                        }))
                        : new Unconditional(decodeExprFp(modName, tt, am.get("expression")));
                    return new CaseAlternative(bs, cg);
                })
            );
            case "Let" -> new ExprLet(
                ann,
                mapList(asArr(m.get("binds")), b -> decodeBindFp(modName, tt, b)),
                decodeExprFp(modName, tt, m.get("expression"))
            );
            default -> throw new IllegalArgumentException("Bad expr: " + et);
        };
    }

    private static Binding decodeBindingFp(String modName, ExprType[] tt, JsonVal v) {
        Map<String, JsonVal> m = asObj(v);
        return new Binding(decodeAnnFp(modName, tt, m.get("annotation"), true), asStr(m.get("identifier")), decodeExprFp(modName, tt, m.get("expression")));
    }

    private static Bind decodeBindFp(String modName, ExprType[] tt, JsonVal v) {
        Map<String, JsonVal> m = asObj(v);
        if ("NonRec".equals(asStr(m.get("bindType")))) {
            return new NonRec(decodeBindingFp(modName, tt, v));
        }
        return new Rec(mapList(asArr(m.get("binds")), b -> decodeBindingFp(modName, tt, b)));
    }

    private static FpModule decodeModuleFp(JsonVal root) {
        Map<String, JsonVal> obj = asObj(root);
        ExprType[] tt = resolveTypeTableFp(obj.get("typeTable"));
        String name = joinDots(decodeStrListFp(obj.get("moduleName")));
        String path = asStr(obj.get("modulePath"));
        Map<String, JsonVal> sp = asObj(obj.get("sourceSpan"));
        List<JsonVal> spStart = asArr(sp.get("start"));
        List<JsonVal> spEnd = asArr(sp.get("end"));
        SourceSpan span = new SourceSpan(
            path,
            new SourcePos((int) asNum(spStart.get(0)), (int) asNum(spStart.get(1))),
            new SourcePos((int) asNum(spEnd.get(0)), (int) asNum(spEnd.get(1)))
        );

        List<Import> imports = mapList(asArr(obj.get("imports")), imVal -> {
            Map<String, JsonVal> im = asObj(imVal);
            return new Import(decodeAnnFp(name, tt, im.get("annotation"), true), joinDots(decodeStrListFp(im.get("moduleName"))));
        });
        List<String> exports = decodeStrListFp(obj.get("exports"));

        List<ReExport> reExports = new ArrayList<>();
        Map<String, JsonVal> reMap = asObj(obj.get("reExports"));
        for (Map.Entry<String, JsonVal> e : reMap.entrySet()) {
            String mn = e.getKey();
            for (JsonVal idVal : asArr(e.getValue())) {
                reExports.add(new ReExport(mn, asStr(idVal)));
            }
        }

        JsonVal ddVal = obj.get("dataDecls");
        List<DataDecl> dataDecls = (ddVal == null || ddVal instanceof JNull) ? List.of() : mapList(asArr(ddVal), dVal -> {
            Map<String, JsonVal> d = asObj(dVal);
            JsonVal dn = d.get("name");
            if (dn == null || dn instanceof JNull) dn = d.get("typeName");
            JsonVal dv = d.get("vars");
            if (dv == null || dv instanceof JNull) dv = d.get("typeVars");
            List<String> vars = (dv == null || dv instanceof JNull) ? List.of() : decodeStrListFp(dv);
            List<DataConstructor> ctors = mapList(asArr(d.get("constructors")), cVal -> {
                Map<String, JsonVal> c = asObj(cVal);
                JsonVal cn = c.get("name");
                if (cn == null || cn instanceof JNull) cn = c.get("constructorName");
                JsonVal cf = c.get("fields");
                if (cf == null || cf instanceof JNull) cf = c.get("fieldTypes");
                return new DataConstructor(asStr(cn), mapList(asArr(cf), fid -> tt[(int) asNum(fid)]));
            });
            return new DataDecl(asStr(dn), vars, ctors);
        });

        JsonVal cdVal = obj.get("classDecls");
        List<ClassDecl> classDecls = (cdVal == null || cdVal instanceof JNull) ? List.of() : mapList(asArr(cdVal), cVal -> {
            Map<String, JsonVal> c = asObj(cVal);
            JsonVal cv = c.get("vars");
            List<String> vars = (cv == null || cv instanceof JNull) ? List.of() : decodeStrListFp(cv);
            List<TConstraint> scs = mapList(asArr(c.get("superclasses")), sVal -> {
                Map<String, JsonVal> s = asObj(sVal);
                return new TConstraint(decodeStrListFp(s.get("fqn")), mapList(asArr(s.get("args")), aid -> tt[(int) asNum(aid)]));
            });
            List<ClassMethod> ms = mapList(asArr(c.get("methods")), mVal -> {
                Map<String, JsonVal> mm = asObj(mVal);
                return new ClassMethod(asStr(mm.get("name")), tt[(int) asNum(mm.get("type"))]);
            });
            return new ClassDecl(asStr(c.get("name")), vars, scs, ms);
        });

        List<Bind> decls = mapList(asArr(obj.get("decls")), b -> decodeBindFp(name, tt, b));

        JsonVal fAnnsVal = obj.get("foreignAnnotations");
        Map<String, JsonVal> fAnns = (fAnnsVal == null || fAnnsVal instanceof JNull) ? Map.of() : asObj(fAnnsVal);
        List<ForeignEntry> foreign = new ArrayList<>(mapList(asArr(obj.get("foreign")), identVal -> {
            String ident = asStr(identVal);
            JsonVal annObj = fAnns.get(ident);
            Optional<ExprType> ty = annObj != null ? decodeAnnFp(name, tt, annObj, false).type() : Optional.empty();
            return new ForeignEntry(ident, ty);
        }));
        foreign.sort(Comparator.comparing(ForeignEntry::ident));

        List<Comment> comments = mapList(asArr(obj.get("comments")), cVal -> {
            Map<String, JsonVal> cm = asObj(cVal);
            JsonVal line = cm.get("LineComment");
            if (line != null) return new Comment("LineComment", asStr(line));
            return new Comment("BlockComment", asStr(cm.get("BlockComment")));
        });

        return new FpModule(name, path, span, imports, exports, reExports, dataDecls, classDecls, decls, foreign, comments);
    }

    // -------------------------------------------------------------------------
    // Imperative (fficc) TAST POJOs & direct decoder
    // -------------------------------------------------------------------------
    private static final class ImpAnn {
        Meta meta;
        ExprType type;
        SourceUsage usage;
    }

    private static final class ImpLit {
        int tag; // 0=int, 1=num, 2=str, 3=char, 4=bool, 5=arr, 6=rec
        int intVal;
        double numVal;
        String strVal;
        boolean boolVal;
        Object[] arrVal;
        String[] recKeys;
        Object[] recVals;
    }

    private static final class ImpBinder {
        int tag; // 0=null, 1=var, 2=lit, 3=ctor, 4=named
        ImpAnn ann;
        String id;
        ImpLit lit;
        String tyMod;
        String tyId;
        String ctMod;
        String ctId;
        ImpBinder[] children;
        ImpBinder namedChild;
    }

    private static final class ImpCaseAlt {
        ImpBinder[] binders;
        boolean isGuarded;
        ImpExpr expr;
        ImpExpr[] guardConds;
        ImpExpr[] guardExprs;
    }

    private static final class ImpBinding {
        ImpAnn ann;
        String id;
        ImpExpr expr;
    }

    private static final class ImpBind {
        boolean isRec;
        ImpBinding single;
        ImpBinding[] recBinds;
    }

    private static final class ImpExpr {
        int tag; // 0=var,1=lit,2=ctor,3=acc,4=upd,5=abs,6=app,7=case,8=let,9=typeApp
        ImpAnn ann;
        String qualMod;
        String qualId;
        ImpLit lit;
        String ctorTy;
        String ctorName;
        String[] ctorFields;
        ImpExpr child1;
        ImpExpr child2;
        String strArg;
        String[] updKeys;
        ImpExpr[] updVals;
        ImpExpr[] caseExprs;
        ImpCaseAlt[] caseAlts;
        ImpBind[] letBinds;
        ExprType typeArg;
    }

    private static final class ImpImport {
        ImpAnn ann;
        String mod;
    }

    private static final class ImpModule {
        String name;
        String path;
        int startLine, startCol, endLine, endCol;
        ImpImport[] imports;
        String[] exports;
        String[] reExportMods;
        String[] reExportIds;
        DataDecl[] dataDecls;
        ClassDecl[] classDecls;
        ImpBind[] decls;
        String[] foreignNames;
        ExprType[] foreignTypes;
        String[] commentKinds;
        String[] commentVals;
    }

    @SuppressWarnings("unchecked")
    private static Map<String, Object> rawObj(Object o) {
        return (Map<String, Object>) o;
    }

    @SuppressWarnings("unchecked")
    private static List<Object> rawList(Object o) {
        return (List<Object>) o;
    }

    private static int rawInt(Object o) {
        if (o instanceof Integer i) return i;
        double d = ((Number) o).doubleValue();
        if (!Double.isFinite(d) || Math.floor(d) != d) throw new IllegalArgumentException("Int");
        long lv = (long) d;
        if (lv == 2147483648L) return Integer.MIN_VALUE;
        if (lv < Integer.MIN_VALUE || lv > Integer.MAX_VALUE) throw new IllegalArgumentException("Int");
        return (int) lv;
    }

    private static String rawStrLit(Object o) {
        if (o instanceof String s) return s;
        List<Object> xs = rawList(o);
        int n = xs.size();
        char[] chars = new char[n];
        for (int i = 0; i < n; i++) {
            chars[i] = (char) ((Number) xs.get(i)).intValue();
        }
        return new String(chars);
    }

    private static String rawJoinDots(Object o) {
        List<Object> xs = rawList(o);
        int n = xs.size();
        if (n == 1) return (String) xs.get(0);
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < n; i++) {
            if (i > 0) sb.append('.');
            sb.append((String) xs.get(i));
        }
        return sb.toString();
    }

    private static List<String> rawStrList(Object o) {
        List<Object> xs = rawList(o);
        int n = xs.size();
        String[] arr = new String[n];
        for (int i = 0; i < n; i++) arr[i] = (String) xs.get(i);
        return Arrays.asList(arr);
    }

    private static int[] rawIntArr(Object o) {
        List<Object> xs = rawList(o);
        int n = xs.size();
        int[] out = new int[n];
        for (int i = 0; i < n; i++) out[i] = ((Number) xs.get(i)).intValue();
        return out;
    }

    private static TypeRef parseTypeRefImp(Object j) {
        if (j instanceof String s) {
            return new RefStatic(primType(s));
        }
        Map<String, Object> m = rawObj(j);
        Object typeObj = m.get("type");
        if (typeObj == null && m.containsKey("TypeVar")) {
            return new RefStatic(new TTypeVar(rawStrLit(m.get("TypeVar"))));
        }
        String t = (String) typeObj;
        return switch (t) {
            case "Int", "Number", "String", "Char", "Boolean", "Unit", "Any" ->
                new RefStatic(primType(t));
            case "TypeVar" -> new RefStatic(new TTypeVar(rawStrLit(m.get("name"))));
            case "TypeLevelString" -> new RefStatic(new TTypeLevelString(rawStrLit(m.get("value"))));
            case "Adt" -> {
                List<String> fqn = rawStrList(m.get("fqn"));
                yield new RefAdt(joinDots(fqn), fqn, rawIntArr(m.get("args")));
            }
            case "TypeApp" -> new RefTypeApp(((Number) m.get("constructor")).intValue(), rawIntArr(m.get("args")));
            case "Func" -> new RefFunc(rawIntArr(m.get("args")), ((Number) m.get("ret")).intValue());
            case "Array" -> new RefArray(((Number) m.get("element")).intValue());
            case "Record" -> new RefRecord(((Number) m.get("row")).intValue());
            case "Row" -> {
                List<Object> rawFs = rawList(m.get("fields"));
                List<RefRowField> fs = new ArrayList<>(rawFs.size());
                for (int i = 0; i < rawFs.size(); i++) {
                    Map<String, Object> fm = rawObj(rawFs.get(i));
                    fs.add(new RefRowField(rawStrLit(fm.get("label")), ((Number) fm.get("type")).intValue()));
                }
                Object tail = m.get("tail");
                yield new RefRow(fs, tail == null ? -1 : ((Number) tail).intValue());
            }
            case "ForAll" -> new RefForAll(rawStrList(m.get("vars")), ((Number) m.get("body")).intValue());
            case "TypeLam" -> new RefTypeLam(rawStrList(m.get("vars")), ((Number) m.get("body")).intValue());
            case "ConstrainedType" -> {
                List<Object> rawCs = rawList(m.get("constraints"));
                List<RefConstraint> cs = new ArrayList<>(rawCs.size());
                for (int i = 0; i < rawCs.size(); i++) {
                    Map<String, Object> cm = rawObj(rawCs.get(i));
                    cs.add(new RefConstraint(rawStrList(cm.get("fqn")), rawIntArr(cm.get("args"))));
                }
                yield new RefConstrained(cs, ((Number) m.get("body")).intValue());
            }
            default -> throw new IllegalArgumentException("Bad typeRef: " + t);
        };
    }

    private static ExprType[] resolveTypeTableImp(Object rawObjVal) {
        if (rawObjVal == null) return new ExprType[0];
        List<Object> raw = rawList(rawObjVal);
        int n = raw.size();
        TypeRef[] refs = new TypeRef[n];
        for (int i = 0; i < n; i++) {
            refs[i] = parseTypeRefImp(raw.get(i));
        }
        return settleTypeTable(refs);
    }

    private static SourceUsage decodeUsageImp(String modName, Map<String, Object> obj) {
        Object uBuObj = obj.get("bindingUsage");
        Object uVuObj = obj.get("variableUse");
        if (uBuObj == null && uVuObj == null) return null;
        Optional<BindingUsage> bu = Optional.empty();
        if (uBuObj != null) {
            Map<String, Object> uBu = rawObj(uBuObj);
            int bid = rawInt(uBu.get("bindingId"));
            Optional<Integer> mu = Optional.empty();
            Object mvObj = uBu.get("maxUses");
            if (mvObj != null) {
                double mv = ((Number) mvObj).doubleValue();
                if (!Double.isFinite(mv) || Math.floor(mv) != mv || mv < 0) {
                    throw new IllegalArgumentException("maxUses");
                }
                if (mv <= 2147483647.0) {
                    mu = Optional.of((int) mv);
                }
            }
            Object escObj = uBu.get("hasEscapingUseContext");
            Optional<Boolean> esc = escObj == null ? Optional.empty() : Optional.of((Boolean) escObj);
            bu = Optional.of(new BindingUsage(new SourceBindingId(modName, bid), mu, esc));
        }
        Optional<VariableUse> vu = Optional.empty();
        if (uVuObj != null) {
            Map<String, Object> uVu = rawObj(uVuObj);
            int bid = rawInt(uVu.get("bindingId"));
            Object lluObj = uVu.get("lastLocalUse");
            Optional<Boolean> llu = Optional.empty();
            if (lluObj != null) {
                if (!Boolean.TRUE.equals(lluObj)) throw new IllegalArgumentException("lastLocalUse");
                llu = Optional.of(Boolean.TRUE);
            }
            vu = Optional.of(new VariableUse(new SourceBindingId(modName, bid), llu));
        }
        return new SourceUsage(bu, vu);
    }

    private static ImpAnn decodeAnnImp(String modName, ExprType[] tt, Object annObj, boolean withUsage) {
        Map<String, Object> m = rawObj(annObj);
        ImpAnn ann = new ImpAnn();
        Object metaObj = m.get("meta");
        if (metaObj != null) {
            Map<String, Object> mm = rawObj(metaObj);
            String mt = (String) mm.get("metaType");
            if ("IsConstructor".equals(mt)) {
                ann.meta = new MetaCtor((String) mm.get("constructorType"), rawStrList(mm.get("identifiers")));
            } else {
                ann.meta = new MetaTag(mt);
            }
        }
        Object tidObj = m.get("type");
        if (tidObj != null) {
            int tid = ((Number) tidObj).intValue();
            if (tid >= 0 && tid < tt.length) ann.type = tt[tid];
        }
        if (withUsage) {
            ann.usage = decodeUsageImp(modName, m);
        }
        return ann;
    }

    private static ImpLit decodeLitImp(String modName, ExprType[] tt, boolean isExpr, Object litObj) {
        Map<String, Object> m = rawObj(litObj);
        String lt = (String) m.get("literalType");
        Object val = m.get("value");
        ImpLit lit = new ImpLit();
        switch (lt) {
            case "IntLiteral" -> { lit.tag = 0; lit.intVal = rawInt(val); }
            case "NumberLiteral" -> { lit.tag = 1; lit.numVal = ((Number) val).doubleValue(); }
            case "StringLiteral" -> { lit.tag = 2; lit.strVal = rawStrLit(val); }
            case "CharLiteral" -> { lit.tag = 3; lit.strVal = (String) val; }
            case "BooleanLiteral" -> { lit.tag = 4; lit.boolVal = (Boolean) val; }
            case "ArrayLiteral" -> {
                lit.tag = 5;
                List<Object> xs = rawList(val);
                int n = xs.size();
                Object[] arr = new Object[n];
                for (int i = 0; i < n; i++) {
                    arr[i] = isExpr ? decodeExprImp(modName, tt, xs.get(i)) : decodeBinderImp(modName, tt, xs.get(i));
                }
                lit.arrVal = arr;
            }
            case "ObjectLiteral" -> {
                lit.tag = 6;
                List<Object> xs = rawList(val);
                int n = xs.size();
                String[] ks = new String[n];
                Object[] vs = new Object[n];
                for (int i = 0; i < n; i++) {
                    List<Object> kv = rawList(xs.get(i));
                    ks[i] = rawStrLit(kv.get(0));
                    vs[i] = isExpr ? decodeExprImp(modName, tt, kv.get(1)) : decodeBinderImp(modName, tt, kv.get(1));
                }
                lit.recKeys = ks;
                lit.recVals = vs;
            }
            default -> throw new IllegalArgumentException("Bad literal: " + lt);
        }
        return lit;
    }

    private static ImpBinder decodeBinderImp(String modName, ExprType[] tt, Object bObj) {
        Map<String, Object> m = rawObj(bObj);
        ImpBinder b = new ImpBinder();
        b.ann = decodeAnnImp(modName, tt, m.get("annotation"), true);
        String bt = (String) m.get("binderType");
        switch (bt) {
            case "NullBinder" -> b.tag = 0;
            case "VarBinder" -> { b.tag = 1; b.id = (String) m.get("identifier"); }
            case "LiteralBinder" -> { b.tag = 2; b.lit = decodeLitImp(modName, tt, false, m.get("literal")); }
            case "ConstructorBinder" -> {
                b.tag = 3;
                Map<String, Object> tyQ = rawObj(m.get("typeName"));
                Object tyMn = tyQ.get("moduleName");
                b.tyMod = tyMn == null ? null : rawJoinDots(tyMn);
                b.tyId = (String) tyQ.get("identifier");
                Object ctObj = m.get("name");
                if (ctObj == null) ctObj = m.get("constructorName");
                Map<String, Object> ctQ = rawObj(ctObj);
                Object ctMn = ctQ.get("moduleName");
                b.ctMod = ctMn == null ? null : rawJoinDots(ctMn);
                b.ctId = (String) ctQ.get("identifier");
                List<Object> bs = rawList(m.get("binders"));
                int n = bs.size();
                ImpBinder[] arr = new ImpBinder[n];
                for (int i = 0; i < n; i++) arr[i] = decodeBinderImp(modName, tt, bs.get(i));
                b.children = arr;
            }
            case "NamedBinder" -> {
                b.tag = 4;
                b.id = (String) m.get("identifier");
                b.namedChild = decodeBinderImp(modName, tt, m.get("binder"));
            }
            default -> throw new IllegalArgumentException("Bad binder: " + bt);
        }
        return b;
    }

    private static ImpExpr decodeExprImp(String modName, ExprType[] tt, Object eObj) {
        Map<String, Object> m = rawObj(eObj);
        ImpExpr e = new ImpExpr();
        e.ann = decodeAnnImp(modName, tt, m.get("annotation"), true);
        String et = (String) m.get("type");
        switch (et) {
            case "Var" -> {
                e.tag = 0;
                Map<String, Object> q = rawObj(m.get("value"));
                Object mn = q.get("moduleName");
                e.qualMod = mn == null ? null : rawJoinDots(mn);
                e.qualId = (String) q.get("identifier");
            }
            case "Literal" -> {
                e.tag = 1;
                e.lit = decodeLitImp(modName, tt, true, m.get("value"));
            }
            case "Constructor" -> {
                e.tag = 2;
                e.ctorTy = (String) m.get("typeName");
                Object ct = m.get("name");
                e.ctorName = (String) (ct != null ? ct : m.get("constructorName"));
                Object fsObj = m.get("fields");
                if (fsObj == null) fsObj = m.get("fieldNames");
                List<Object> fs = rawList(fsObj);
                int n = fs.size();
                String[] arr = new String[n];
                for (int i = 0; i < n; i++) arr[i] = rawStrLit(fs.get(i));
                e.ctorFields = arr;
            }
            case "Accessor" -> {
                e.tag = 3;
                e.child1 = decodeExprImp(modName, tt, m.get("expression"));
                e.strArg = rawStrLit(m.get("fieldName"));
            }
            case "ObjectUpdate" -> {
                e.tag = 4;
                e.child1 = decodeExprImp(modName, tt, m.get("expression"));
                List<Object> us = rawList(m.get("updates"));
                int n = us.size();
                String[] ks = new String[n];
                ImpExpr[] vs = new ImpExpr[n];
                for (int i = 0; i < n; i++) {
                    List<Object> kv = rawList(us.get(i));
                    ks[i] = rawStrLit(kv.get(0));
                    vs[i] = decodeExprImp(modName, tt, kv.get(1));
                }
                e.updKeys = ks;
                e.updVals = vs;
            }
            case "Abs" -> {
                e.tag = 5;
                e.strArg = (String) m.get("argument");
                e.child1 = decodeExprImp(modName, tt, m.get("body"));
            }
            case "App" -> {
                e.tag = 6;
                e.child1 = decodeExprImp(modName, tt, m.get("abstraction"));
                e.child2 = decodeExprImp(modName, tt, m.get("argument"));
            }
            case "Case" -> {
                e.tag = 7;
                List<Object> ces = rawList(m.get("caseExpressions"));
                int en = ces.size();
                ImpExpr[] exprs = new ImpExpr[en];
                for (int i = 0; i < en; i++) exprs[i] = decodeExprImp(modName, tt, ces.get(i));
                e.caseExprs = exprs;
                List<Object> rawAlts = rawList(m.get("caseAlternatives"));
                int an = rawAlts.size();
                ImpCaseAlt[] alts = new ImpCaseAlt[an];
                for (int i = 0; i < an; i++) {
                    Map<String, Object> am = rawObj(rawAlts.get(i));
                    ImpCaseAlt alt = new ImpCaseAlt();
                    List<Object> bds = rawList(am.get("binders"));
                    int bn = bds.size();
                    ImpBinder[] barr = new ImpBinder[bn];
                    for (int j = 0; j < bn; j++) barr[j] = decodeBinderImp(modName, tt, bds.get(j));
                    alt.binders = barr;
                    alt.isGuarded = Boolean.TRUE.equals(am.get("isGuarded"));
                    if (alt.isGuarded) {
                        List<Object> ges = rawList(am.get("expressions"));
                        int gn = ges.size();
                        ImpExpr[] gcs = new ImpExpr[gn];
                        ImpExpr[] gvs = new ImpExpr[gn];
                        for (int j = 0; j < gn; j++) {
                            Map<String, Object> gm = rawObj(ges.get(j));
                            gcs[j] = decodeExprImp(modName, tt, gm.get("guard"));
                            gvs[j] = decodeExprImp(modName, tt, gm.get("expression"));
                        }
                        alt.guardConds = gcs;
                        alt.guardExprs = gvs;
                    } else {
                        alt.expr = decodeExprImp(modName, tt, am.get("expression"));
                    }
                    alts[i] = alt;
                }
                e.caseAlts = alts;
            }
            case "Let" -> {
                e.tag = 8;
                List<Object> bs = rawList(m.get("binds"));
                int bn = bs.size();
                ImpBind[] arr = new ImpBind[bn];
                for (int i = 0; i < bn; i++) arr[i] = decodeBindImp(modName, tt, bs.get(i));
                e.letBinds = arr;
                e.child1 = decodeExprImp(modName, tt, m.get("expression"));
            }
            case "TypeApp" -> {
                e.tag = 9;
                e.child1 = decodeExprImp(modName, tt, m.get("expression"));
                e.typeArg = tt[((Number) m.get("typeArgument")).intValue()];
            }
            default -> throw new IllegalArgumentException("Bad expr: " + et);
        }
        return e;
    }

    private static ImpBind decodeBindImp(String modName, ExprType[] tt, Object bObj) {
        Map<String, Object> m = rawObj(bObj);
        ImpBind b = new ImpBind();
        if ("NonRec".equals(m.get("bindType"))) {
            b.isRec = false;
            ImpBinding single = new ImpBinding();
            single.ann = decodeAnnImp(modName, tt, m.get("annotation"), true);
            single.id = (String) m.get("identifier");
            single.expr = decodeExprImp(modName, tt, m.get("expression"));
            b.single = single;
        } else {
            b.isRec = true;
            List<Object> bs = rawList(m.get("binds"));
            int n = bs.size();
            ImpBinding[] arr = new ImpBinding[n];
            for (int i = 0; i < n; i++) {
                Map<String, Object> item = rawObj(bs.get(i));
                ImpBinding bd = new ImpBinding();
                bd.ann = decodeAnnImp(modName, tt, item.get("annotation"), true);
                bd.id = (String) item.get("identifier");
                bd.expr = decodeExprImp(modName, tt, item.get("expression"));
                arr[i] = bd;
            }
            b.recBinds = arr;
        }
        return b;
    }

    private static ImpModule decodeModuleImp(Object rootObj) {
        Map<String, Object> obj = rawObj(rootObj);
        ImpModule mod = new ImpModule();
        ExprType[] tt = resolveTypeTableImp(obj.get("typeTable"));
        String name = rawJoinDots(obj.get("moduleName"));
        mod.name = name;
        mod.path = (String) obj.get("modulePath");
        Map<String, Object> sp = rawObj(obj.get("sourceSpan"));
        List<Object> spStart = rawList(sp.get("start"));
        List<Object> spEnd = rawList(sp.get("end"));
        mod.startLine = ((Number) spStart.get(0)).intValue();
        mod.startCol = ((Number) spStart.get(1)).intValue();
        mod.endLine = ((Number) spEnd.get(0)).intValue();
        mod.endCol = ((Number) spEnd.get(1)).intValue();

        List<Object> rawImports = rawList(obj.get("imports"));
        ImpImport[] imports = new ImpImport[rawImports.size()];
        for (int i = 0; i < imports.length; i++) {
            Map<String, Object> im = rawObj(rawImports.get(i));
            ImpImport ii = new ImpImport();
            ii.ann = decodeAnnImp(name, tt, im.get("annotation"), true);
            ii.mod = rawJoinDots(im.get("moduleName"));
            imports[i] = ii;
        }
        mod.imports = imports;

        List<Object> rawExports = rawList(obj.get("exports"));
        String[] exports = new String[rawExports.size()];
        for (int i = 0; i < exports.length; i++) exports[i] = (String) rawExports.get(i);
        mod.exports = exports;

        Map<String, Object> reMap = rawObj(obj.get("reExports"));
        int reTotal = 0;
        for (Object v : reMap.values()) reTotal += rawList(v).size();
        String[] reMods = new String[reTotal];
        String[] reIds = new String[reTotal];
        int rePos = 0;
        for (Map.Entry<String, Object> e : reMap.entrySet()) {
            String mn = e.getKey();
            List<Object> ids = rawList(e.getValue());
            for (int i = 0; i < ids.size(); i++) {
                reMods[rePos] = mn;
                reIds[rePos] = (String) ids.get(i);
                rePos++;
            }
        }
        mod.reExportMods = reMods;
        mod.reExportIds = reIds;

        Object ddObj = obj.get("dataDecls");
        if (ddObj != null) {
            List<Object> rawDd = rawList(ddObj);
            DataDecl[] dds = new DataDecl[rawDd.size()];
            for (int i = 0; i < dds.length; i++) {
                Map<String, Object> d = rawObj(rawDd.get(i));
                Object dn = d.get("name");
                if (dn == null) dn = d.get("typeName");
                Object dv = d.get("vars");
                if (dv == null) dv = d.get("typeVars");
                List<String> vars = dv == null ? List.of() : rawStrList(dv);
                List<Object> rawCs = rawList(d.get("constructors"));
                List<DataConstructor> ctors = new ArrayList<>(rawCs.size());
                for (int j = 0; j < rawCs.size(); j++) {
                    Map<String, Object> c = rawObj(rawCs.get(j));
                    Object cn = c.get("name");
                    if (cn == null) cn = c.get("constructorName");
                    Object cf = c.get("fields");
                    if (cf == null) cf = c.get("fieldTypes");
                    List<Object> fids = rawList(cf);
                    ExprType[] fts = new ExprType[fids.size()];
                    for (int k = 0; k < fts.length; k++) fts[k] = tt[((Number) fids.get(k)).intValue()];
                    ctors.add(new DataConstructor((String) cn, Arrays.asList(fts)));
                }
                dds[i] = new DataDecl((String) dn, vars, ctors);
            }
            mod.dataDecls = dds;
        } else {
            mod.dataDecls = new DataDecl[0];
        }

        Object cdObj = obj.get("classDecls");
        if (cdObj != null) {
            List<Object> rawCd = rawList(cdObj);
            ClassDecl[] cds = new ClassDecl[rawCd.size()];
            for (int i = 0; i < cds.length; i++) {
                Map<String, Object> c = rawObj(rawCd.get(i));
                Object cv = c.get("vars");
                List<String> vars = cv == null ? List.of() : rawStrList(cv);
                List<Object> rawScs = rawList(c.get("superclasses"));
                List<TConstraint> scs = new ArrayList<>(rawScs.size());
                for (int j = 0; j < rawScs.size(); j++) {
                    Map<String, Object> s = rawObj(rawScs.get(j));
                    List<Object> aids = rawList(s.get("args"));
                    ExprType[] ats = new ExprType[aids.size()];
                    for (int k = 0; k < ats.length; k++) ats[k] = tt[((Number) aids.get(k)).intValue()];
                    scs.add(new TConstraint(rawStrList(s.get("fqn")), Arrays.asList(ats)));
                }
                List<Object> rawMs = rawList(c.get("methods"));
                List<ClassMethod> ms = new ArrayList<>(rawMs.size());
                for (int j = 0; j < rawMs.size(); j++) {
                    Map<String, Object> mm = rawObj(rawMs.get(j));
                    ms.add(new ClassMethod((String) mm.get("name"), tt[((Number) mm.get("type")).intValue()]));
                }
                cds[i] = new ClassDecl((String) c.get("name"), vars, scs, ms);
            }
            mod.classDecls = cds;
        } else {
            mod.classDecls = new ClassDecl[0];
        }

        List<Object> rawDecls = rawList(obj.get("decls"));
        ImpBind[] decls = new ImpBind[rawDecls.size()];
        for (int i = 0; i < decls.length; i++) decls[i] = decodeBindImp(name, tt, rawDecls.get(i));
        mod.decls = decls;

        Object fAnnsObj = obj.get("foreignAnnotations");
        Map<String, Object> fAnns = fAnnsObj == null ? Map.of() : rawObj(fAnnsObj);
        List<Object> rawFor = rawList(obj.get("foreign"));
        int fnLen = rawFor.size();
        String[] fNames = new String[fnLen];
        for (int i = 0; i < fnLen; i++) fNames[i] = (String) rawFor.get(i);
        Arrays.sort(fNames);
        ExprType[] fTypes = new ExprType[fnLen];
        for (int i = 0; i < fnLen; i++) {
            Object annO = fAnns.get(fNames[i]);
            if (annO != null) {
                fTypes[i] = decodeAnnImp(name, tt, annO, false).type;
            }
        }
        mod.foreignNames = fNames;
        mod.foreignTypes = fTypes;

        List<Object> rawCom = rawList(obj.get("comments"));
        int cnLen = rawCom.size();
        String[] cKinds = new String[cnLen];
        String[] cVals = new String[cnLen];
        for (int i = 0; i < cnLen; i++) {
            Map<String, Object> cm = rawObj(rawCom.get(i));
            Object line = cm.get("LineComment");
            if (line != null) {
                cKinds[i] = "LineComment";
                cVals[i] = (String) line;
            } else {
                cKinds[i] = "BlockComment";
                cVals[i] = (String) cm.get("BlockComment");
            }
        }
        mod.commentKinds = cKinds;
        mod.commentVals = cVals;
        return mod;
    }

    // -------------------------------------------------------------------------
    // Pure JDK JSON Parsers (FP JsonVal parser + fast imperative Object parser)
    // -------------------------------------------------------------------------
    private static final class FpJsonParser {
        private final String s;
        private final int len;
        private int pos;

        FpJsonParser(String s) {
            this.s = s;
            this.len = s.length();
        }

        JsonVal parse() {
            JsonVal v = parseValue();
            skipWs();
            if (pos != len) throw new IllegalArgumentException("Trailing token at " + pos);
            return v;
        }

        private void skipWs() {
            while (pos < len) {
                char c = s.charAt(pos);
                if (c == ' ' || c == '\t' || c == '\n' || c == '\r') pos++;
                else break;
            }
        }

        private JsonVal parseValue() {
            skipWs();
            if (pos >= len) throw new IllegalArgumentException("Unexpected EOF");
            return switch (s.charAt(pos)) {
                case 'n' -> { pos += 4; yield JNull.INSTANCE; }
                case 't' -> { pos += 4; yield JBool.TRUE; }
                case 'f' -> { pos += 5; yield JBool.FALSE; }
                case '"' -> new JStr(parseString());
                case '[' -> parseArray();
                case '{' -> parseObject();
                default -> new JNum(parseNumber());
            };
        }

        private String parseString() {
            pos++;
            int start = pos;
            while (pos < len) {
                char c = s.charAt(pos);
                if (c == '"') {
                    String res = s.substring(start, pos);
                    pos++;
                    return res;
                }
                if (c == '\\') break;
                pos++;
            }
            StringBuilder sb = new StringBuilder(pos - start + 16);
            sb.append(s, start, pos);
            while (pos < len) {
                char c = s.charAt(pos++);
                if (c == '"') return sb.toString();
                if (c != '\\') {
                    sb.append(c);
                    continue;
                }
                char e = s.charAt(pos++);
                switch (e) {
                    case '"' -> sb.append('"');
                    case '\\' -> sb.append('\\');
                    case '/' -> sb.append('/');
                    case 'b' -> sb.append('\b');
                    case 'f' -> sb.append('\f');
                    case 'n' -> sb.append('\n');
                    case 'r' -> sb.append('\r');
                    case 't' -> sb.append('\t');
                    case 'u' -> {
                        int code = Integer.parseInt(s, pos, pos + 4, 16);
                        pos += 4;
                        sb.append((char) code);
                    }
                    default -> throw new IllegalArgumentException("Bad escape: " + e);
                }
            }
            throw new IllegalArgumentException("Unterminated string");
        }

        private double parseNumber() {
            int start = pos;
            if (pos < len && s.charAt(pos) == '-') pos++;
            boolean isInt = true;
            while (pos < len) {
                char c = s.charAt(pos);
                if (c >= '0' && c <= '9') {
                    pos++;
                } else if (c == '.' || c == 'e' || c == 'E' || c == '+' || c == '-') {
                    isInt = false;
                    pos++;
                } else {
                    break;
                }
            }
            if (isInt && pos - start <= 15) {
                return Long.parseLong(s, start, pos, 10);
            }
            return Double.parseDouble(s.substring(start, pos));
        }

        private JArr parseArray() {
            pos++;
            skipWs();
            if (pos < len && s.charAt(pos) == ']') {
                pos++;
                return new JArr(List.of());
            }
            List<JsonVal> items = new ArrayList<>();
            while (true) {
                items.add(parseValue());
                skipWs();
                char c = s.charAt(pos++);
                if (c == ']') return new JArr(items);
                if (c != ',') throw new IllegalArgumentException("Expected ',' or ']'");
            }
        }

        private JObj parseObject() {
            pos++;
            skipWs();
            if (pos < len && s.charAt(pos) == '}') {
                pos++;
                return new JObj(Map.of());
            }
            Map<String, JsonVal> map = new LinkedHashMap<>(8);
            while (true) {
                skipWs();
                String key = parseString();
                skipWs();
                if (s.charAt(pos++) != ':') throw new IllegalArgumentException("Expected ':'");
                map.put(key, parseValue());
                skipWs();
                char c = s.charAt(pos++);
                if (c == '}') return new JObj(map);
                if (c != ',') throw new IllegalArgumentException("Expected ',' or '}'");
            }
        }
    }

    private static final class ImpJsonParser {
        private final char[] buf;
        private final int len;
        private int pos;
        private char[] strScratch = new char[256];

        ImpJsonParser(String s) {
            this.buf = s.toCharArray();
            this.len = buf.length;
        }

        Object parse() {
            Object v = parseValue();
            skipWs();
            if (pos != len) throw new IllegalArgumentException("Trailing token at " + pos);
            return v;
        }

        private void skipWs() {
            char[] b = buf;
            int p = pos;
            int n = len;
            while (p < n) {
                char c = b[p];
                if (c == ' ' || c == '\t' || c == '\n' || c == '\r') p++;
                else break;
            }
            pos = p;
        }

        private Object parseValue() {
            skipWs();
            if (pos >= len) throw new IllegalArgumentException("Unexpected EOF");
            return switch (buf[pos]) {
                case 'n' -> { pos += 4; yield null; }
                case 't' -> { pos += 4; yield Boolean.TRUE; }
                case 'f' -> { pos += 5; yield Boolean.FALSE; }
                case '"' -> parseString();
                case '[' -> parseArray();
                case '{' -> parseObject();
                default -> parseNumber();
            };
        }

        private String parseString() {
            char[] b = buf;
            int p = pos + 1;
            int start = p;
            int n = len;
            while (p < n) {
                char c = b[p];
                if (c == '"') {
                    pos = p + 1;
                    return new String(b, start, p - start);
                }
                if (c == '\\') break;
                p++;
            }
            int outLen = p - start;
            char[] out = strScratch;
            if (outLen + 32 > out.length) {
                out = new char[Math.max(out.length * 2, outLen + 64)];
                strScratch = out;
            }
            System.arraycopy(b, start, out, 0, outLen);
            while (p < n) {
                char c = b[p++];
                if (c == '"') {
                    pos = p;
                    return new String(out, 0, outLen);
                }
                if (outLen + 2 >= out.length) {
                    char[] grown = new char[out.length * 2];
                    System.arraycopy(out, 0, grown, 0, outLen);
                    out = grown;
                    strScratch = out;
                }
                if (c != '\\') {
                    out[outLen++] = c;
                    continue;
                }
                char e = b[p++];
                switch (e) {
                    case '"' -> out[outLen++] = '"';
                    case '\\' -> out[outLen++] = '\\';
                    case '/' -> out[outLen++] = '/';
                    case 'b' -> out[outLen++] = '\b';
                    case 'f' -> out[outLen++] = '\f';
                    case 'n' -> out[outLen++] = '\n';
                    case 'r' -> out[outLen++] = '\r';
                    case 't' -> out[outLen++] = '\t';
                    case 'u' -> {
                        int code = (hexVal(b[p]) << 12) | (hexVal(b[p + 1]) << 8)
                            | (hexVal(b[p + 2]) << 4) | hexVal(b[p + 3]);
                        p += 4;
                        out[outLen++] = (char) code;
                    }
                    default -> throw new IllegalArgumentException("Bad escape: " + e);
                }
            }
            throw new IllegalArgumentException("Unterminated string");
        }

        private static int hexVal(char c) {
            if (c >= '0' && c <= '9') return c - '0';
            if (c >= 'a' && c <= 'f') return c - 'a' + 10;
            if (c >= 'A' && c <= 'F') return c - 'A' + 10;
            throw new IllegalArgumentException("Bad hex digit: " + c);
        }

        private Number parseNumber() {
            char[] b = buf;
            int p = pos;
            int start = p;
            int n = len;
            boolean neg = false;
            if (p < n && b[p] == '-') {
                neg = true;
                p++;
            }
            long intVal = 0;
            int digits = 0;
            boolean isInt = true;
            while (p < n) {
                char c = b[p];
                if (c >= '0' && c <= '9') {
                    if (digits < 15) {
                        intVal = intVal * 10 + (c - '0');
                    } else {
                        isInt = false;
                    }
                    digits++;
                    p++;
                } else if (c == '.' || c == 'e' || c == 'E' || c == '+' || c == '-') {
                    isInt = false;
                    p++;
                    while (p < n) {
                        char c2 = b[p];
                        if ((c2 >= '0' && c2 <= '9') || c2 == '.' || c2 == 'e' || c2 == 'E' || c2 == '+' || c2 == '-') {
                            p++;
                        } else {
                            break;
                        }
                    }
                    break;
                } else {
                    break;
                }
            }
            pos = p;
            if (isInt && digits > 0) {
                long signed = neg ? -intVal : intVal;
                if (signed >= Integer.MIN_VALUE && signed <= Integer.MAX_VALUE) {
                    return Integer.valueOf((int) signed);
                }
                return Double.valueOf((double) signed);
            }
            return Double.valueOf(Double.parseDouble(new String(b, start, p - start)));
        }

        private List<Object> parseArray() {
            pos++;
            skipWs();
            if (pos < len && buf[pos] == ']') {
                pos++;
                return List.of();
            }
            ArrayList<Object> items = new ArrayList<>();
            while (true) {
                items.add(parseValue());
                skipWs();
                char c = buf[pos++];
                if (c == ']') return items;
                if (c != ',') throw new IllegalArgumentException("Expected ',' or ']'");
            }
        }

        private Map<String, Object> parseObject() {
            pos++;
            skipWs();
            if (pos < len && buf[pos] == '}') {
                pos++;
                return Map.of();
            }
            LinkedHashMap<String, Object> map = new LinkedHashMap<>(8);
            while (true) {
                skipWs();
                String key = parseString();
                skipWs();
                if (buf[pos++] != ':') throw new IllegalArgumentException("Expected ':'");
                map.put(key, parseValue());
                skipWs();
                char c = buf[pos++];
                if (c == '}') return map;
                if (c != ',') throw new IllegalArgumentException("Expected ',' or '}'");
            }
        }
    }

    // -------------------------------------------------------------------------
    // Canonical Fingerprinter (matching Test.JsonTypedAst.purs 1-to-1)
    // -------------------------------------------------------------------------
    private static String sha256(String canonicalJson) throws Exception {
        MessageDigest md = MessageDigest.getInstance("SHA-256");
        byte[] digest = md.digest(canonicalJson.getBytes(StandardCharsets.UTF_8));
        StringBuilder hex = new StringBuilder(64);
        for (byte b : digest) {
            hex.append(Character.forDigit((b >>> 4) & 0xf, 16));
            hex.append(Character.forDigit(b & 0xf, 16));
        }
        return hex.toString();
    }

    private static void writeStrList(StringBuilder out, List<String> xs) {
        out.append('[');
        for (int i = 0; i < xs.size(); i++) {
            if (i > 0) out.append(',');
            writeString(out, xs.get(i), true);
        }
        out.append(']');
    }

    private static void writeStrArray(StringBuilder out, String[] xs) {
        out.append('[');
        for (int i = 0; i < xs.length; i++) {
            if (i > 0) out.append(',');
            writeString(out, xs[i], true);
        }
        out.append(']');
    }

    private static void writeSpan(StringBuilder out, String path, int sl, int sc, int el, int ec) {
        out.append("[\"SourceSpan\",");
        writeString(out, path, true);
        out.append(",[\"SourcePos\",").append(sl).append(',').append(sc)
            .append("],[\"SourcePos\",").append(el).append(',').append(ec).append("]]");
    }

    private static void writeType(StringBuilder out, ExprType t) {
        if (t instanceof TPrim p) {
            out.append("[\"").append(p.kind()).append("\"]");
        } else if (t instanceof TTypeVar tv) {
            out.append("[\"TypeVar\",");
            writeString(out, tv.name(), true);
            out.append(']');
        } else if (t instanceof TTypeLevelString tls) {
            out.append("[\"TypeLevelString\",");
            writeString(out, tls.value(), true);
            out.append(']');
        } else if (t instanceof TArray ar) {
            out.append("[\"Array\",");
            writeType(out, ar.element());
            out.append(']');
        } else if (t instanceof TAdt adt) {
            out.append("[\"ADT\",");
            writeString(out, adt.name(), true);
            out.append(',');
            writeStrList(out, adt.fqn());
            out.append(",[");
            List<ExprType> args = adt.args();
            for (int i = 0; i < args.size(); i++) {
                if (i > 0) out.append(',');
                writeType(out, args.get(i));
            }
            out.append("]]");
        } else if (t instanceof TTypeApp ta) {
            out.append("[\"TypeApp\",");
            writeType(out, ta.base());
            out.append(",[");
            List<ExprType> args = ta.args();
            for (int i = 0; i < args.size(); i++) {
                if (i > 0) out.append(',');
                writeType(out, args.get(i));
            }
            out.append("]]");
        } else if (t instanceof TFunc fn) {
            out.append("[\"Func\",[");
            List<ExprType> args = fn.args();
            for (int i = 0; i < args.size(); i++) {
                if (i > 0) out.append(',');
                writeType(out, args.get(i));
            }
            out.append("],");
            writeType(out, fn.ret());
            out.append(']');
        } else if (t instanceof TRow rw) {
            out.append("[\"Row\",[");
            List<TRowField> fs = rw.fields();
            for (int i = 0; i < fs.size(); i++) {
                if (i > 0) out.append(',');
                TRowField f = fs.get(i);
                out.append('[');
                writeString(out, f.label(), true);
                out.append(',');
                writeType(out, f.type());
                out.append(']');
            }
            out.append("],");
            if (rw.tail().isPresent()) {
                out.append("[\"Just\",");
                writeType(out, rw.tail().get());
                out.append(']');
            } else {
                out.append("[\"Nothing\"]");
            }
            out.append(']');
        } else if (t instanceof TRecord rc) {
            out.append("[\"Record\",");
            writeType(out, rc.row());
            out.append(']');
        } else if (t instanceof TForAll fa) {
            out.append("[\"ForAll\",");
            writeStrList(out, fa.vars());
            out.append(',');
            writeType(out, fa.body());
            out.append(']');
        } else if (t instanceof TTypeLam tl) {
            out.append("[\"TypeLam\",");
            writeStrList(out, tl.vars());
            out.append(',');
            writeType(out, tl.body());
            out.append(']');
        } else if (t instanceof TConstrained ct) {
            out.append("[\"ConstrainedType\",[");
            List<TConstraint> cs = ct.constraints();
            for (int i = 0; i < cs.size(); i++) {
                if (i > 0) out.append(',');
                writeConstraint(out, cs.get(i));
            }
            out.append("],");
            writeType(out, ct.body());
            out.append(']');
        }
    }

    private static void writeConstraint(StringBuilder out, TConstraint c) {
        out.append('[');
        writeStrList(out, c.fqn());
        out.append(",[");
        List<ExprType> args = c.args();
        for (int i = 0; i < args.size(); i++) {
            if (i > 0) out.append(',');
            writeType(out, args.get(i));
        }
        out.append("]]");
    }

    private static void writeMeta(StringBuilder out, Meta m) {
        if (m instanceof MetaCtor c) {
            out.append("[\"IsConstructor\",[");
            writeString(out, c.ctorType(), true);
            out.append("],");
            writeStrList(out, c.ids());
            out.append(']');
        } else if (m instanceof MetaTag mt) {
            out.append('[');
            writeString(out, mt.kind(), true);
            out.append(']');
        }
    }

    private static void writeBid(StringBuilder out, SourceBindingId b) {
        out.append("[\"SourceBindingId\",");
        writeString(out, b.modName(), true);
        out.append(',').append(b.id()).append(']');
    }

    private static void writeUsage(StringBuilder out, SourceUsage u) {
        out.append("[\"SourceUsage\",");
        if (u.bu().isPresent()) {
            BindingUsage b = u.bu().get();
            out.append("[\"Just\",[\"BindingUsage\",");
            writeBid(out, b.binding());
            out.append(',');
            if (b.maxUses().isPresent()) out.append("[\"Just\",").append(b.maxUses().get()).append(']');
            else out.append("[\"Nothing\"]");
            out.append(',');
            if (b.esc().isPresent()) out.append("[\"Just\",").append(b.esc().get() ? "true" : "false").append(']');
            else out.append("[\"Nothing\"]");
            out.append("]]");
        } else {
            out.append("[\"Nothing\"]");
        }
        out.append(',');
        if (u.vu().isPresent()) {
            VariableUse v = u.vu().get();
            out.append("[\"Just\",[\"VariableUse\",");
            writeBid(out, v.binding());
            out.append(',');
            if (v.lastLocalUse().isPresent()) out.append("[\"Just\",").append(v.lastLocalUse().get() ? "true" : "false").append(']');
            else out.append("[\"Nothing\"]");
            out.append("]]");
        } else {
            out.append("[\"Nothing\"]");
        }
        out.append(']');
    }

    private static void writeAnnFields(StringBuilder out, Meta meta, ExprType type, SourceUsage usage) {
        out.append("[\"Ann\",");
        writeSpan(out, "<internal>", 0, 0, 0, 0);
        out.append(',');
        if (meta != null) {
            out.append("[\"Just\",");
            writeMeta(out, meta);
            out.append(']');
        } else {
            out.append("[\"Nothing\"]");
        }
        out.append(',');
        if (type != null) {
            out.append("[\"Just\",");
            writeType(out, type);
            out.append(']');
        } else {
            out.append("[\"Nothing\"]");
        }
        out.append(',');
        if (usage != null) {
            out.append("[\"Just\",");
            writeUsage(out, usage);
            out.append(']');
        } else {
            out.append("[\"Nothing\"]");
        }
        out.append(']');
    }

    private static void writeAnnFp(StringBuilder out, Ann a) {
        writeAnnFields(out, a.meta().orElse(null), a.type().orElse(null), a.usage().orElse(null));
    }

    private static void writeQual(StringBuilder out, String mod, String id) {
        out.append("[\"Qualified\",");
        if (mod != null) {
            out.append("[\"Just\",");
            writeString(out, mod, true);
            out.append(']');
        } else {
            out.append("[\"Nothing\"]");
        }
        out.append(',');
        writeString(out, id, true);
        out.append(']');
    }

    private static <T> void writeLitFp(StringBuilder out, Literal<T> lit, java.util.function.BiConsumer<StringBuilder, T> w) {
        if (lit instanceof LitInt<T> i) {
            out.append("[\"LitInt\",").append(i.value()).append(']');
        } else if (lit instanceof LitNumber<T> n) {
            out.append("[\"LitNumber\",");
            writeNumber(out, n.value());
            out.append(']');
        } else if (lit instanceof LitString<T> s) {
            out.append("[\"LitString\",");
            writeString(out, s.value(), true);
            out.append(']');
        } else if (lit instanceof LitChar<T> c) {
            out.append("[\"LitChar\",");
            writeString(out, c.value(), true);
            out.append(']');
        } else if (lit instanceof LitBoolean<T> b) {
            out.append("[\"LitBoolean\",").append(b.value() ? "true" : "false").append(']');
        } else if (lit instanceof LitArray<T> a) {
            out.append("[\"LitArray\",[");
            List<T> xs = a.value();
            for (int i = 0; i < xs.size(); i++) {
                if (i > 0) out.append(',');
                w.accept(out, xs.get(i));
            }
            out.append("]]");
        } else if (lit instanceof LitRecord<T> r) {
            out.append("[\"LitRecord\",[");
            List<Prop<T>> xs = r.value();
            for (int i = 0; i < xs.size(); i++) {
                if (i > 0) out.append(',');
                Prop<T> p = xs.get(i);
                out.append("[\"Prop\",");
                writeString(out, p.key(), true);
                out.append(',');
                w.accept(out, p.value());
                out.append(']');
            }
            out.append("]]");
        }
    }

    private static void writeBinderFp(StringBuilder out, Binder b) {
        if (b instanceof BinderNull bn) {
            out.append("[\"BinderNull\",");
            writeAnnFp(out, bn.ann());
            out.append(']');
        } else if (b instanceof BinderVar bv) {
            out.append("[\"BinderVar\",");
            writeAnnFp(out, bv.ann());
            out.append(',');
            writeString(out, bv.id(), true);
            out.append(']');
        } else if (b instanceof BinderNamed bn) {
            out.append("[\"BinderNamed\",");
            writeAnnFp(out, bn.ann());
            out.append(',');
            writeString(out, bn.id(), true);
            out.append(',');
            writeBinderFp(out, bn.binder());
            out.append(']');
        } else if (b instanceof BinderLit bl) {
            out.append("[\"BinderLit\",");
            writeAnnFp(out, bl.ann());
            out.append(',');
            writeLitFp(out, bl.lit(), JavaTast::writeBinderFp);
            out.append(']');
        } else if (b instanceof BinderConstructor bc) {
            out.append("[\"BinderConstructor\",");
            writeAnnFp(out, bc.ann());
            out.append(',');
            writeQual(out, bc.ty().mod().orElse(null), bc.ty().id());
            out.append(',');
            writeQual(out, bc.ct().mod().orElse(null), bc.ct().id());
            out.append(",[");
            List<Binder> bs = bc.binders();
            for (int i = 0; i < bs.size(); i++) {
                if (i > 0) out.append(',');
                writeBinderFp(out, bs.get(i));
            }
            out.append("]]");
        }
    }

    private static void writeExprFp(StringBuilder out, Expr e) {
        if (e instanceof ExprVar ev) {
            out.append("[\"ExprVar\",");
            writeAnnFp(out, ev.ann());
            out.append(',');
            writeQual(out, ev.val().mod().orElse(null), ev.val().id());
            out.append(']');
        } else if (e instanceof ExprLit el) {
            out.append("[\"ExprLit\",");
            writeAnnFp(out, el.ann());
            out.append(',');
            writeLitFp(out, el.lit(), JavaTast::writeExprFp);
            out.append(']');
        } else if (e instanceof ExprConstructor ec) {
            out.append("[\"ExprConstructor\",");
            writeAnnFp(out, ec.ann());
            out.append(',');
            writeString(out, ec.ty(), true);
            out.append(',');
            writeString(out, ec.ct(), true);
            out.append(',');
            writeStrList(out, ec.fields());
            out.append(']');
        } else if (e instanceof ExprAccessor ea) {
            out.append("[\"ExprAccessor\",");
            writeAnnFp(out, ea.ann());
            out.append(',');
            writeExprFp(out, ea.expr());
            out.append(',');
            writeString(out, ea.field(), true);
            out.append(']');
        } else if (e instanceof ExprUpdate eu) {
            out.append("[\"ExprUpdate\",");
            writeAnnFp(out, eu.ann());
            out.append(',');
            writeExprFp(out, eu.expr());
            out.append(",[");
            List<Prop<Expr>> us = eu.updates();
            for (int i = 0; i < us.size(); i++) {
                if (i > 0) out.append(',');
                Prop<Expr> p = us.get(i);
                out.append("[\"Prop\",");
                writeString(out, p.key(), true);
                out.append(',');
                writeExprFp(out, p.value());
                out.append(']');
            }
            out.append("]]");
        } else if (e instanceof ExprAbs ea) {
            out.append("[\"ExprAbs\",");
            writeAnnFp(out, ea.ann());
            out.append(',');
            writeString(out, ea.arg(), true);
            out.append(',');
            writeExprFp(out, ea.body());
            out.append(']');
        } else if (e instanceof ExprApp ea) {
            out.append("[\"ExprApp\",");
            writeAnnFp(out, ea.ann());
            out.append(',');
            writeExprFp(out, ea.fn());
            out.append(',');
            writeExprFp(out, ea.arg());
            out.append(']');
        } else if (e instanceof ExprCase ec) {
            out.append("[\"ExprCase\",");
            writeAnnFp(out, ec.ann());
            out.append(",[");
            List<Expr> es = ec.exprs();
            for (int i = 0; i < es.size(); i++) {
                if (i > 0) out.append(',');
                writeExprFp(out, es.get(i));
            }
            out.append("],[");
            List<CaseAlternative> alts = ec.alts();
            for (int i = 0; i < alts.size(); i++) {
                if (i > 0) out.append(',');
                CaseAlternative a = alts.get(i);
                out.append("[\"CaseAlternative\",[");
                List<Binder> bs = a.binders();
                for (int j = 0; j < bs.size(); j++) {
                    if (j > 0) out.append(',');
                    writeBinderFp(out, bs.get(j));
                }
                out.append("],");
                if (a.guard() instanceof Unconditional u) {
                    out.append("[\"Unconditional\",");
                    writeExprFp(out, u.expr());
                    out.append(']');
                } else if (a.guard() instanceof Guarded g) {
                    out.append("[\"Guarded\",[");
                    List<Guard> gs = g.guards();
                    for (int j = 0; j < gs.size(); j++) {
                        if (j > 0) out.append(',');
                        Guard gg = gs.get(j);
                        out.append("[\"Guard\",");
                        writeExprFp(out, gg.cond());
                        out.append(',');
                        writeExprFp(out, gg.expr());
                        out.append(']');
                    }
                    out.append("]]");
                }
                out.append(']');
            }
            out.append("]]");
        } else if (e instanceof ExprLet el) {
            out.append("[\"ExprLet\",");
            writeAnnFp(out, el.ann());
            out.append(",[");
            List<Bind> bs = el.binds();
            for (int i = 0; i < bs.size(); i++) {
                if (i > 0) out.append(',');
                writeBindFp(out, bs.get(i));
            }
            out.append("],");
            writeExprFp(out, el.expr());
            out.append(']');
        } else if (e instanceof ExprTypeApp et) {
            out.append("[\"ExprTypeApp\",");
            writeAnnFp(out, et.ann());
            out.append(',');
            writeExprFp(out, et.expr());
            out.append(',');
            writeType(out, et.type());
            out.append(']');
        }
    }

    private static void writeBindingFp(StringBuilder out, Binding b) {
        out.append("[\"Binding\",");
        writeAnnFp(out, b.ann());
        out.append(',');
        writeString(out, b.id(), true);
        out.append(',');
        writeExprFp(out, b.expr());
        out.append(']');
    }

    private static void writeBindFp(StringBuilder out, Bind b) {
        if (b instanceof NonRec nr) {
            out.append("[\"NonRec\",");
            writeBindingFp(out, nr.binding());
            out.append(']');
        } else if (b instanceof Rec r) {
            out.append("[\"Rec\",[");
            List<Binding> bs = r.bindings();
            for (int i = 0; i < bs.size(); i++) {
                if (i > 0) out.append(',');
                writeBindingFp(out, bs.get(i));
            }
            out.append("]]");
        }
    }

    private static void writeDataDecl(StringBuilder out, DataDecl d) {
        out.append("[\"DataDecl\",");
        writeString(out, d.name(), true);
        out.append(',');
        writeStrList(out, d.vars());
        out.append(",[");
        List<DataConstructor> cs = d.ctors();
        for (int i = 0; i < cs.size(); i++) {
            if (i > 0) out.append(',');
            DataConstructor c = cs.get(i);
            out.append("[\"DataConstructor\",");
            writeString(out, c.name(), true);
            out.append(",[");
            List<ExprType> fs = c.fields();
            for (int j = 0; j < fs.size(); j++) {
                if (j > 0) out.append(',');
                writeType(out, fs.get(j));
            }
            out.append("]]");
        }
        out.append("]]");
    }

    private static void writeClassDecl(StringBuilder out, ClassDecl c) {
        out.append("[\"ClassDecl\",");
        writeString(out, c.name(), true);
        out.append(',');
        writeStrList(out, c.vars());
        out.append(",[");
        List<TConstraint> scs = c.superclasses();
        for (int i = 0; i < scs.size(); i++) {
            if (i > 0) out.append(',');
            writeConstraint(out, scs.get(i));
        }
        out.append("],[");
        List<ClassMethod> ms = c.methods();
        for (int i = 0; i < ms.size(); i++) {
            if (i > 0) out.append(',');
            ClassMethod m = ms.get(i);
            out.append('[');
            writeString(out, m.name(), true);
            out.append(',');
            writeType(out, m.type());
            out.append(']');
        }
        out.append("]]");
    }

    private static String fingerprintFp(FpModule m) throws Exception {
        StringBuilder out = new StringBuilder(4096);
        out.append("[\"Module\",");
        writeString(out, m.name(), true);
        out.append(',');
        writeString(out, m.path(), true);
        out.append(',');
        writeSpan(out, m.span().path(), m.span().start().line(), m.span().start().column(), m.span().end().line(), m.span().end().column());
        out.append(",[");
        for (int i = 0; i < m.imports().size(); i++) {
            if (i > 0) out.append(',');
            Import im = m.imports().get(i);
            out.append("[\"Import\",");
            writeAnnFp(out, im.ann());
            out.append(',');
            writeString(out, im.mod(), true);
            out.append(']');
        }
        out.append("],");
        writeStrList(out, m.exports());
        out.append(",[");
        for (int i = 0; i < m.reExports().size(); i++) {
            if (i > 0) out.append(',');
            ReExport r = m.reExports().get(i);
            out.append("[\"ReExport\",");
            writeString(out, r.mod(), true);
            out.append(',');
            writeString(out, r.id(), true);
            out.append(']');
        }
        out.append("],[");
        for (int i = 0; i < m.dataDecls().size(); i++) {
            if (i > 0) out.append(',');
            writeDataDecl(out, m.dataDecls().get(i));
        }
        out.append("],[");
        for (int i = 0; i < m.classDecls().size(); i++) {
            if (i > 0) out.append(',');
            writeClassDecl(out, m.classDecls().get(i));
        }
        out.append("],[");
        for (int i = 0; i < m.decls().size(); i++) {
            if (i > 0) out.append(',');
            writeBindFp(out, m.decls().get(i));
        }
        out.append("],[");
        for (int i = 0; i < m.foreign().size(); i++) {
            if (i > 0) out.append(',');
            ForeignEntry fe = m.foreign().get(i);
            out.append('[');
            writeString(out, fe.ident(), true);
            out.append(',');
            if (fe.type().isPresent()) {
                out.append("[\"Just\",");
                writeType(out, fe.type().get());
                out.append(']');
            } else {
                out.append("[\"Nothing\"]");
            }
            out.append(']');
        }
        out.append("],[");
        for (int i = 0; i < m.comments().size(); i++) {
            if (i > 0) out.append(',');
            Comment c = m.comments().get(i);
            out.append('[');
            writeString(out, c.kind(), true);
            out.append(',');
            writeString(out, c.value(), true);
            out.append(']');
        }
        out.append("]]");
        return sha256(out.toString());
    }

    // Imperative AST fingerprinter
    private static void writeLitImp(StringBuilder out, ImpLit lit, boolean isExpr) {
        switch (lit.tag) {
            case 0 -> out.append("[\"LitInt\",").append(lit.intVal).append(']');
            case 1 -> { out.append("[\"LitNumber\","); writeNumber(out, lit.numVal); out.append(']'); }
            case 2 -> { out.append("[\"LitString\","); writeString(out, lit.strVal, true); out.append(']'); }
            case 3 -> { out.append("[\"LitChar\","); writeString(out, lit.strVal, true); out.append(']'); }
            case 4 -> out.append("[\"LitBoolean\",").append(lit.boolVal ? "true" : "false").append(']');
            case 5 -> {
                out.append("[\"LitArray\",[");
                for (int i = 0; i < lit.arrVal.length; i++) {
                    if (i > 0) out.append(',');
                    if (isExpr) writeExprImp(out, (ImpExpr) lit.arrVal[i]);
                    else writeBinderImp(out, (ImpBinder) lit.arrVal[i]);
                }
                out.append("]]");
            }
            case 6 -> {
                out.append("[\"LitRecord\",[");
                for (int i = 0; i < lit.recKeys.length; i++) {
                    if (i > 0) out.append(',');
                    out.append("[\"Prop\",");
                    writeString(out, lit.recKeys[i], true);
                    out.append(',');
                    if (isExpr) writeExprImp(out, (ImpExpr) lit.recVals[i]);
                    else writeBinderImp(out, (ImpBinder) lit.recVals[i]);
                    out.append(']');
                }
                out.append("]]");
            }
            default -> throw new IllegalStateException("Bad lit tag: " + lit.tag);
        }
    }

    private static void writeBinderImp(StringBuilder out, ImpBinder b) {
        switch (b.tag) {
            case 0 -> {
                out.append("[\"BinderNull\",");
                writeAnnFields(out, b.ann.meta, b.ann.type, b.ann.usage);
                out.append(']');
            }
            case 1 -> {
                out.append("[\"BinderVar\",");
                writeAnnFields(out, b.ann.meta, b.ann.type, b.ann.usage);
                out.append(',');
                writeString(out, b.id, true);
                out.append(']');
            }
            case 2 -> {
                out.append("[\"BinderLit\",");
                writeAnnFields(out, b.ann.meta, b.ann.type, b.ann.usage);
                out.append(',');
                writeLitImp(out, b.lit, false);
                out.append(']');
            }
            case 3 -> {
                out.append("[\"BinderConstructor\",");
                writeAnnFields(out, b.ann.meta, b.ann.type, b.ann.usage);
                out.append(',');
                writeQual(out, b.tyMod, b.tyId);
                out.append(',');
                writeQual(out, b.ctMod, b.ctId);
                out.append(",[");
                for (int i = 0; i < b.children.length; i++) {
                    if (i > 0) out.append(',');
                    writeBinderImp(out, b.children[i]);
                }
                out.append("]]");
            }
            case 4 -> {
                out.append("[\"BinderNamed\",");
                writeAnnFields(out, b.ann.meta, b.ann.type, b.ann.usage);
                out.append(',');
                writeString(out, b.id, true);
                out.append(',');
                writeBinderImp(out, b.namedChild);
                out.append(']');
            }
            default -> throw new IllegalStateException("Bad binder tag: " + b.tag);
        }
    }

    private static void writeExprImp(StringBuilder out, ImpExpr e) {
        switch (e.tag) {
            case 0 -> {
                out.append("[\"ExprVar\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeQual(out, e.qualMod, e.qualId);
                out.append(']');
            }
            case 1 -> {
                out.append("[\"ExprLit\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeLitImp(out, e.lit, true);
                out.append(']');
            }
            case 2 -> {
                out.append("[\"ExprConstructor\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeString(out, e.ctorTy, true);
                out.append(',');
                writeString(out, e.ctorName, true);
                out.append(',');
                writeStrArray(out, e.ctorFields);
                out.append(']');
            }
            case 3 -> {
                out.append("[\"ExprAccessor\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeExprImp(out, e.child1);
                out.append(',');
                writeString(out, e.strArg, true);
                out.append(']');
            }
            case 4 -> {
                out.append("[\"ExprUpdate\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeExprImp(out, e.child1);
                out.append(",[");
                for (int i = 0; i < e.updKeys.length; i++) {
                    if (i > 0) out.append(',');
                    out.append("[\"Prop\",");
                    writeString(out, e.updKeys[i], true);
                    out.append(',');
                    writeExprImp(out, e.updVals[i]);
                    out.append(']');
                }
                out.append("]]");
            }
            case 5 -> {
                out.append("[\"ExprAbs\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeString(out, e.strArg, true);
                out.append(',');
                writeExprImp(out, e.child1);
                out.append(']');
            }
            case 6 -> {
                out.append("[\"ExprApp\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeExprImp(out, e.child1);
                out.append(',');
                writeExprImp(out, e.child2);
                out.append(']');
            }
            case 7 -> {
                out.append("[\"ExprCase\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(",[");
                for (int i = 0; i < e.caseExprs.length; i++) {
                    if (i > 0) out.append(',');
                    writeExprImp(out, e.caseExprs[i]);
                }
                out.append("],[");
                for (int i = 0; i < e.caseAlts.length; i++) {
                    if (i > 0) out.append(',');
                    ImpCaseAlt a = e.caseAlts[i];
                    out.append("[\"CaseAlternative\",[");
                    for (int j = 0; j < a.binders.length; j++) {
                        if (j > 0) out.append(',');
                        writeBinderImp(out, a.binders[j]);
                    }
                    out.append("],");
                    if (a.isGuarded) {
                        out.append("[\"Guarded\",[");
                        for (int j = 0; j < a.guardConds.length; j++) {
                            if (j > 0) out.append(',');
                            out.append("[\"Guard\",");
                            writeExprImp(out, a.guardConds[j]);
                            out.append(',');
                            writeExprImp(out, a.guardExprs[j]);
                            out.append(']');
                        }
                        out.append("]]");
                    } else {
                        out.append("[\"Unconditional\",");
                        writeExprImp(out, a.expr);
                        out.append(']');
                    }
                    out.append(']');
                }
                out.append("]]");
            }
            case 8 -> {
                out.append("[\"ExprLet\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(",[");
                for (int i = 0; i < e.letBinds.length; i++) {
                    if (i > 0) out.append(',');
                    writeBindImp(out, e.letBinds[i]);
                }
                out.append("],");
                writeExprImp(out, e.child1);
                out.append(']');
            }
            case 9 -> {
                out.append("[\"ExprTypeApp\",");
                writeAnnFields(out, e.ann.meta, e.ann.type, e.ann.usage);
                out.append(',');
                writeExprImp(out, e.child1);
                out.append(',');
                writeType(out, e.typeArg);
                out.append(']');
            }
            default -> throw new IllegalStateException("Bad expr tag: " + e.tag);
        }
    }

    private static void writeBindingImp(StringBuilder out, ImpBinding b) {
        out.append("[\"Binding\",");
        writeAnnFields(out, b.ann.meta, b.ann.type, b.ann.usage);
        out.append(',');
        writeString(out, b.id, true);
        out.append(',');
        writeExprImp(out, b.expr);
        out.append(']');
    }

    private static void writeBindImp(StringBuilder out, ImpBind b) {
        if (!b.isRec) {
            out.append("[\"NonRec\",");
            writeBindingImp(out, b.single);
            out.append(']');
        } else {
            out.append("[\"Rec\",[");
            for (int i = 0; i < b.recBinds.length; i++) {
                if (i > 0) out.append(',');
                writeBindingImp(out, b.recBinds[i]);
            }
            out.append("]]");
        }
    }

    private static String fingerprintImp(ImpModule m) throws Exception {
        StringBuilder out = new StringBuilder(4096);
        out.append("[\"Module\",");
        writeString(out, m.name, true);
        out.append(',');
        writeString(out, m.path, true);
        out.append(',');
        writeSpan(out, m.path, m.startLine, m.startCol, m.endLine, m.endCol);
        out.append(",[");
        for (int i = 0; i < m.imports.length; i++) {
            if (i > 0) out.append(',');
            ImpImport im = m.imports[i];
            out.append("[\"Import\",");
            writeAnnFields(out, im.ann.meta, im.ann.type, im.ann.usage);
            out.append(',');
            writeString(out, im.mod, true);
            out.append(']');
        }
        out.append("],");
        writeStrArray(out, m.exports);
        out.append(",[");
        for (int i = 0; i < m.reExportMods.length; i++) {
            if (i > 0) out.append(',');
            out.append("[\"ReExport\",");
            writeString(out, m.reExportMods[i], true);
            out.append(',');
            writeString(out, m.reExportIds[i], true);
            out.append(']');
        }
        out.append("],[");
        for (int i = 0; i < m.dataDecls.length; i++) {
            if (i > 0) out.append(',');
            writeDataDecl(out, m.dataDecls[i]);
        }
        out.append("],[");
        for (int i = 0; i < m.classDecls.length; i++) {
            if (i > 0) out.append(',');
            writeClassDecl(out, m.classDecls[i]);
        }
        out.append("],[");
        for (int i = 0; i < m.decls.length; i++) {
            if (i > 0) out.append(',');
            writeBindImp(out, m.decls[i]);
        }
        out.append("],[");
        for (int i = 0; i < m.foreignNames.length; i++) {
            if (i > 0) out.append(',');
            out.append('[');
            writeString(out, m.foreignNames[i], true);
            out.append(',');
            if (m.foreignTypes[i] != null) {
                out.append("[\"Just\",");
                writeType(out, m.foreignTypes[i]);
                out.append(']');
            } else {
                out.append("[\"Nothing\"]");
            }
            out.append(']');
        }
        out.append("],[");
        for (int i = 0; i < m.commentKinds.length; i++) {
            if (i > 0) out.append(',');
            out.append('[');
            writeString(out, m.commentKinds[i], true);
            out.append(',');
            writeString(out, m.commentVals[i], true);
            out.append(']');
        }
        out.append("]]");
        return sha256(out.toString());
    }

    // Generic JSON canonical writer for parse-phase hashing & final JSON output
    private static String hashGenericJson(Object val, boolean fpMode) throws Exception {
        StringBuilder sb = new StringBuilder(1024);
        if (fpMode) {
            writeJsonVal(sb, (JsonVal) val);
        } else {
            writeGeneric(sb, val, true);
        }
        return sha256(sb.toString());
    }

    private static void writeJsonVal(StringBuilder out, JsonVal v) {
        if (v instanceof JNull) {
            out.append("null");
        } else if (v instanceof JBool b) {
            out.append(b.value() ? "true" : "false");
        } else if (v instanceof JNum n) {
            writeNumber(out, n.value());
        } else if (v instanceof JStr s) {
            writeString(out, s.value(), true);
        } else if (v instanceof JArr a) {
            out.append('[');
            List<JsonVal> xs = a.items();
            for (int i = 0; i < xs.size(); i++) {
                if (i > 0) out.append(',');
                writeJsonVal(out, xs.get(i));
            }
            out.append(']');
        } else if (v instanceof JObj o) {
            out.append('{');
            TreeMap<String, JsonVal> sorted = new TreeMap<>(o.fields());
            boolean first = true;
            for (Map.Entry<String, JsonVal> e : sorted.entrySet()) {
                if (!first) out.append(',');
                first = false;
                writeString(out, e.getKey(), true);
                out.append(':');
                writeJsonVal(out, e.getValue());
            }
            out.append('}');
        }
    }

    private static void writeGeneric(StringBuilder out, Object value, boolean canonical) {
        if (value == null) {
            out.append("null");
        } else if (value instanceof Boolean b) {
            out.append(b ? "true" : "false");
        } else if (value instanceof Number num) {
            writeNumber(out, num.doubleValue());
        } else if (value instanceof String s) {
            writeString(out, s, canonical);
        } else if (value instanceof List<?> list) {
            out.append('[');
            for (int i = 0; i < list.size(); i++) {
                if (i > 0) out.append(',');
                writeGeneric(out, list.get(i), canonical);
            }
            out.append(']');
        } else if (value instanceof Map<?, ?> map) {
            out.append('{');
            Map<?, ?> ordered = canonical ? new TreeMap<>(map) : map;
            boolean first = true;
            for (Map.Entry<?, ?> entry : ordered.entrySet()) {
                if (!first) out.append(',');
                first = false;
                writeString(out, String.valueOf(entry.getKey()), canonical);
                out.append(':');
                writeGeneric(out, entry.getValue(), canonical);
            }
            out.append('}');
        } else {
            out.append("null");
        }
    }

    private static void writeNumber(StringBuilder out, double d) {
        if (Double.isNaN(d) || Double.isInfinite(d)) {
            out.append("null");
            return;
        }
        if (d == 0.0) {
            out.append('0');
            return;
        }
        double abs = Math.abs(d);
        if (d == Math.rint(d) && abs < 1e15) {
            out.append((long) d);
            return;
        }
        if (abs >= 1e-6 && abs < 1e21) {
            out.append(BigDecimal.valueOf(d).stripTrailingZeros().toPlainString());
            return;
        }
        String raw = Double.toString(d).toLowerCase();
        int eIdx = raw.indexOf('e');
        if (eIdx >= 0) {
            String mant = raw.substring(0, eIdx);
            if (mant.endsWith(".0")) mant = mant.substring(0, mant.length() - 2);
            String exp = raw.substring(eIdx + 1);
            if (!exp.startsWith("-") && !exp.startsWith("+")) exp = "+" + exp;
            out.append(mant).append('e').append(exp);
        } else {
            out.append(raw);
        }
    }

    private static void writeString(StringBuilder out, String s, boolean escapeHtml) {
        out.append('"');
        int len = s.length();
        for (int i = 0; i < len; i++) {
            char ch = s.charAt(i);
            switch (ch) {
                case '"' -> out.append("\\\"");
                case '\\' -> out.append("\\\\");
                case '\b' -> out.append("\\b");
                case '\f' -> out.append("\\f");
                case '\n' -> out.append("\\n");
                case '\r' -> out.append("\\r");
                case '\t' -> out.append("\\t");
                case '<' -> out.append(escapeHtml ? "\\u003c" : "<");
                case '>' -> out.append(escapeHtml ? "\\u003e" : ">");
                case '&' -> out.append(escapeHtml ? "\\u0026" : "&");
                case '\u2028' -> out.append(escapeHtml ? "\\u2028" : "\u2028");
                case '\u2029' -> out.append(escapeHtml ? "\\u2029" : "\u2029");
                default -> {
                    if (ch < 0x20) {
                        out.append(String.format("\\u%04x", (int) ch));
                    } else {
                        out.append(ch);
                    }
                }
            }
        }
        out.append('"');
    }

    private static String readCorpusText() throws Exception {
        String envPath = System.getenv("DIAG_CORPUS");
        Path chosen = null;
        if (envPath != null && !envPath.isEmpty()) {
            chosen = Paths.get(envPath);
        } else {
            Path[] candidates = {
                Paths.get("test/fixtures/json-typed-ast/tast-corpus.json.gz"),
                Paths.get("../../../test/fixtures/json-typed-ast/tast-corpus.json.gz")
            };
            for (Path p : candidates) {
                if (Files.isRegularFile(p)) {
                    chosen = p;
                    break;
                }
            }
        }
        if (chosen == null) {
            throw new IllegalStateException("DIAG_CORPUS is not set and test/fixtures/json-typed-ast/tast-corpus.json.gz was not found");
        }
        if (chosen.toString().endsWith(".gz")) {
            try (InputStream fis = Files.newInputStream(chosen);
                 GZIPInputStream gis = new GZIPInputStream(fis);
                 ByteArrayOutputStream baos = new ByteArrayOutputStream()) {
                byte[] buf = new byte[16384];
                int r;
                while ((r = gis.read(buf)) != -1) {
                    baos.write(buf, 0, r);
                }
                return baos.toString(StandardCharsets.UTF_8);
            }
        }
        return Files.readString(chosen, StandardCharsets.UTF_8);
    }

    @SuppressWarnings("unchecked")
    public static void main(String[] args) throws Exception {
        String mode = args.length > 0 ? args[0] : "ffi";
        if (!"ffi".equals(mode) && !"fficc".equals(mode)) {
            System.err.println("Usage: java JavaTast <ffi|fficc>");
            System.exit(1);
        }
        boolean fpMode = "ffi".equals(mode);

        String rawCorpus = readCorpusText();
        List<Object> entries = (List<Object>) new ImpJsonParser(rawCorpus).parse();
        int n = entries.size();
        String[] texts = new String[n];
        for (int i = 0; i < n; i++) {
            Map<String, Object> entry = (Map<String, Object>) entries.get(i);
            texts[i] = (String) entry.get("contents");
        }

        Object[] parsed = new Object[n];
        String[] expectedJson = new String[n];
        String[] expectedAst = new String[n];
        for (int i = 0; i < n; i++) {
            if (fpMode) {
                JsonVal p = new FpJsonParser(texts[i]).parse();
                parsed[i] = p;
                expectedJson[i] = hashGenericJson(p, true);
                expectedAst[i] = fingerprintFp(decodeModuleFp(p));
            } else {
                Object p = new ImpJsonParser(texts[i]).parse();
                parsed[i] = p;
                expectedJson[i] = hashGenericJson(p, false);
                expectedAst[i] = fingerprintImp(decodeModuleImp(p));
            }
        }

        String[] phases = new String[] { "parse", "decode", "combined" };
        String requested = System.getenv("DIAG_PHASES");
        if (requested != null && !requested.isEmpty()) {
            String[] parts = requested.split(",");
            phases = new String[parts.length];
            for (int i = 0; i < parts.length; i++) {
                phases[i] = parts[i].trim();
            }
        }

        Map<String, Object> phaseReports = new LinkedHashMap<>();
        for (String phase : phases) {
            List<Object> samples = new ArrayList<>();
            double best = Double.POSITIVE_INFINITY;
            for (int pass = 0; pass < 7; pass++) {
                Object[] results = new Object[n];
                long start = System.nanoTime();
                for (int i = 0; i < n; i++) {
                    Object res;
                    if ("parse".equals(phase)) {
                        res = fpMode ? new FpJsonParser(texts[i]).parse() : new ImpJsonParser(texts[i]).parse();
                    } else if ("decode".equals(phase)) {
                        res = fpMode ? decodeModuleFp((JsonVal) parsed[i]) : decodeModuleImp(parsed[i]);
                    } else if ("combined".equals(phase)) {
                        res = fpMode
                            ? decodeModuleFp(new FpJsonParser(texts[i]).parse())
                            : decodeModuleImp(new ImpJsonParser(texts[i]).parse());
                    } else {
                        throw new IllegalArgumentException("Unknown phase: " + phase);
                    }
                    results[i] = res;
                    diagnosticSink = res;
                }
                double elapsedUs = (System.nanoTime() - start) / 1000.0;
                for (int i = 0; i < n; i++) {
                    String got;
                    String exp;
                    if ("parse".equals(phase)) {
                        got = hashGenericJson(results[i], fpMode);
                        exp = expectedJson[i];
                    } else {
                        got = fpMode ? fingerprintFp((FpModule) results[i]) : fingerprintImp((ImpModule) results[i]);
                        exp = expectedAst[i];
                    }
                    if (!got.equals(exp)) {
                        throw new IllegalStateException("Unstable " + phase + " output at index " + i);
                    }
                }
                if (pass >= 2) {
                    if (elapsedUs < best) best = elapsedUs;
                    Map<String, Object> sample = new LinkedHashMap<>();
                    sample.put("time_us", elapsedUs);
                    samples.add(sample);
                }
            }
            Map<String, Object> phaseMap = new LinkedHashMap<>();
            phaseMap.put("samples", samples);
            phaseMap.put("time_us", best);
            phaseReports.put(phase, phaseMap);
        }

        Map<String, Object> report = new LinkedHashMap<>();
        report.put("backend", "java-" + mode);
        report.put("modules", (double) n);
        report.put("fingerprints", List.of(expectedAst));
        report.put("json_fingerprints", List.of(expectedJson));
        report.put("phases", phaseReports);
        report.put("java", System.getProperty("java.version"));

        StringBuilder out = new StringBuilder(4096);
        writeGeneric(out, report, false);
        System.out.println(out.toString());
    }
}
