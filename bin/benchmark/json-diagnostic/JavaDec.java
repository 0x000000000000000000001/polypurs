import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.TreeMap;
import java.util.function.Function;

/**
 * FP-style (ffi) and imperative (fficc) Java FFI benchmarks for the JSON Decoding diagnostic.
 * Usage: java JavaDec <ffi|fficc>
 * Reads DIAG_CORPUS or defaults to test/fixtures/json-decoding/corpus.json.
 */
public final class JavaDec {
    private static volatile Object diagnosticSink;

    // -------------------------------------------------------------------------
    // Argonaut-compatible decode error tree (for 17/17 exact SHA-256 oracle)
    // -------------------------------------------------------------------------
    private sealed interface DecodeError permits ErrType, ErrMissing, ErrKey, ErrIndex, ErrNamed {}
    private record ErrType(String expected) implements DecodeError {}
    private record ErrMissing() implements DecodeError {}
    private record ErrKey(String key, DecodeError inner) implements DecodeError {}
    private record ErrIndex(int index, DecodeError inner) implements DecodeError {}
    private record ErrNamed(String name, DecodeError inner) implements DecodeError {}

    private static String printError(DecodeError err) {
        StringBuilder sb = new StringBuilder(128);
        sb.append("An error occurred while decoding a JSON value:");
        DecodeError cur = err;
        while (true) {
            if (cur instanceof ErrKey k) {
                sb.append("\n  At object key '").append(k.key()).append("':");
                cur = k.inner();
            } else if (cur instanceof ErrIndex idx) {
                sb.append("\n  At array index ").append(idx.index()).append(":");
                cur = idx.inner();
            } else if (cur instanceof ErrNamed nm) {
                sb.append("\n  Under '").append(nm.name()).append("':");
                cur = nm.inner();
            } else if (cur instanceof ErrMissing) {
                sb.append("\n  No value was found.");
                return sb.toString();
            } else if (cur instanceof ErrType t) {
                sb.append("\n  Expected value of type '").append(t.expected()).append("'.");
                return sb.toString();
            }
        }
    }

    // -------------------------------------------------------------------------
    // FP-style (ffi): immutable JsonValue ADT, Either combinators, records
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

    private sealed interface Either<L, R> permits Left, Right {
        default <T> Either<L, T> flatMap(Function<R, Either<L, T>> f) {
            if (this instanceof Right<L, R> r) {
                return f.apply(r.value());
            }
            @SuppressWarnings("unchecked")
            Either<L, T> left = (Either<L, T>) this;
            return left;
        }

        default <T> Either<L, T> map(Function<R, T> f) {
            if (this instanceof Right<L, R> r) {
                return new Right<>(f.apply(r.value()));
            }
            @SuppressWarnings("unchecked")
            Either<L, T> left = (Either<L, T>) this;
            return left;
        }
    }
    private record Left<L, R>(L error) implements Either<L, R> {}
    private record Right<L, R>(R value) implements Either<L, R> {}

    private static <R> Either<DecodeError, R> ok(R value) { return new Right<>(value); }
    private static <R> Either<DecodeError, R> err(DecodeError e) { return new Left<>(e); }

    private record FpProfile(String city, Optional<String> note, List<Double> scores) {}
    private record FpUser(int id, String name, boolean active, Optional<FpProfile> profile, List<String> tags) {}
    private record FpItem(String sku, int quantity, double price) {}
    private sealed interface FpEvent permits FpView, FpPurchase {}
    private record FpView(String path, Optional<Integer> duration) implements FpEvent {}
    private record FpPurchase(int orderId, List<FpItem> items) implements FpEvent {}
    private record FpPayload(int version, Optional<String> next, List<FpUser> users, List<FpEvent> events) {}

    private static Either<DecodeError, String> dStr(JsonVal v) {
        return v instanceof JStr s ? ok(s.value()) : err(new ErrType("String"));
    }

    private static Either<DecodeError, Boolean> dBool(JsonVal v) {
        return v instanceof JBool b ? ok(b.value()) : err(new ErrType("Boolean"));
    }

    private static Either<DecodeError, Double> dNum(JsonVal v) {
        if (v instanceof JNum n && Double.isFinite(n.value())) {
            return ok(n.value());
        }
        return err(new ErrType("Number"));
    }

    private static Either<DecodeError, Integer> dInt(JsonVal v) {
        if (!(v instanceof JNum n)) {
            return err(new ErrType("Number"));
        }
        double d = n.value();
        if (!Double.isFinite(d) || Math.floor(d) != d || d < -2147483648.0 || d > 2147483647.0) {
            return err(new ErrType("Integer"));
        }
        return ok((int) d);
    }

    private static <T> Either<DecodeError, List<T>> traverseArr(JsonVal v, Function<JsonVal, Either<DecodeError, T>> dec) {
        if (!(v instanceof JArr arr)) {
            return err(new ErrType("Array"));
        }
        List<JsonVal> items = arr.items();
        List<T> out = new ArrayList<>(items.size());
        for (int i = 0; i < items.size(); i++) {
            Either<DecodeError, T> r = dec.apply(items.get(i));
            if (r instanceof Left<DecodeError, T> l) {
                return err(new ErrNamed("Array", new ErrIndex(i, l.error())));
            }
            out.add(((Right<DecodeError, T>) r).value());
        }
        return ok(List.copyOf(out));
    }

    private static <T> Either<DecodeError, T> req(Map<String, JsonVal> obj, String key, Function<JsonVal, Either<DecodeError, T>> dec) {
        JsonVal v = obj.get(key);
        if (v == null) {
            return err(new ErrKey(key, new ErrMissing()));
        }
        Either<DecodeError, T> r = dec.apply(v);
        if (r instanceof Left<DecodeError, T> l) {
            return err(new ErrKey(key, l.error()));
        }
        return r;
    }

    private static <T> Either<DecodeError, Optional<T>> opt(Map<String, JsonVal> obj, String key, Function<JsonVal, Either<DecodeError, T>> dec) {
        JsonVal v = obj.get(key);
        if (v == null || v instanceof JNull) {
            return ok(Optional.empty());
        }
        Either<DecodeError, T> r = dec.apply(v);
        if (r instanceof Left<DecodeError, T> l) {
            return err(new ErrKey(key, l.error()));
        }
        return ok(Optional.of(((Right<DecodeError, T>) r).value()));
    }

    // Record field order matches PureScript RowToList alphabetical priority.
    private static Either<DecodeError, FpProfile> dProfileFp(JsonVal v) {
        if (!(v instanceof JObj o)) return err(new ErrType("Object"));
        Map<String, JsonVal> f = o.fields();
        return req(f, "city", JavaDec::dStr).flatMap(city ->
            opt(f, "note", JavaDec::dStr).flatMap(note ->
                req(f, "scores", xs -> traverseArr(xs, JavaDec::dNum)).map(scores ->
                    new FpProfile(city, note, scores))));
    }

    private static Either<DecodeError, FpUser> dUserFp(JsonVal v) {
        if (!(v instanceof JObj o)) return err(new ErrType("Object"));
        Map<String, JsonVal> f = o.fields();
        return req(f, "active", JavaDec::dBool).flatMap(active ->
            req(f, "id", JavaDec::dInt).flatMap(id ->
                req(f, "name", JavaDec::dStr).flatMap(name ->
                    opt(f, "profile", JavaDec::dProfileFp).flatMap(profile ->
                        req(f, "tags", xs -> traverseArr(xs, JavaDec::dStr)).map(tags ->
                            new FpUser(id, name, active, profile, tags))))));
    }

    private static Either<DecodeError, FpItem> dItemFp(JsonVal v) {
        if (!(v instanceof JObj o)) return err(new ErrType("Object"));
        Map<String, JsonVal> f = o.fields();
        return req(f, "price", JavaDec::dNum).flatMap(price ->
            req(f, "quantity", JavaDec::dInt).flatMap(quantity ->
                req(f, "sku", JavaDec::dStr).map(sku ->
                    new FpItem(sku, quantity, price))));
    }

    private static Either<DecodeError, FpEvent> dEventFp(JsonVal v) {
        if (!(v instanceof JObj o)) return err(new ErrType("Object"));
        Map<String, JsonVal> f = o.fields();
        return req(f, "tag", JavaDec::dStr).flatMap(tag -> {
            if ("view".equals(tag)) {
                return req(f, "path", JavaDec::dStr).flatMap(path ->
                    opt(f, "duration", JavaDec::dInt).map(duration ->
                        new FpView(path, duration)));
            }
            if ("purchase".equals(tag)) {
                return req(f, "orderId", JavaDec::dInt).flatMap(orderId ->
                    req(f, "items", xs -> traverseArr(xs, JavaDec::dItemFp)).map(items ->
                        new FpPurchase(orderId, items)));
            }
            return err(new ErrType("Event tag"));
        });
    }

    private static Either<DecodeError, FpPayload> dPayloadFp(JsonVal v) {
        if (!(v instanceof JObj o)) return err(new ErrType("Object"));
        Map<String, JsonVal> f = o.fields();
        return req(f, "events", xs -> traverseArr(xs, JavaDec::dEventFp)).flatMap(events ->
            opt(f, "next", JavaDec::dStr).flatMap(next ->
                req(f, "users", xs -> traverseArr(xs, JavaDec::dUserFp)).flatMap(users ->
                    req(f, "version", JavaDec::dInt).map(version ->
                        new FpPayload(version, next, users, events)))));
    }

    // -------------------------------------------------------------------------
    // Imperative (fficc): direct mutable POJOs, primitive arrays, tight loops
    // -------------------------------------------------------------------------
    private static final class ImpProfile {
        String city;
        String note;
        double[] scores;
    }

    private static final class ImpUser {
        int id;
        String name;
        boolean active;
        ImpProfile profile;
        String[] tags;
    }

    private static final class ImpItem {
        String sku;
        int quantity;
        double price;
    }

    private static final class ImpEvent {
        boolean isPurchase;
        String path;
        Integer duration;
        int orderId;
        ImpItem[] items;
    }

    private static final class ImpPayload {
        int version;
        String next;
        ImpUser[] users;
        ImpEvent[] events;
    }

    private static final class ImpResult {
        final ImpPayload payload;
        final DecodeError error;

        ImpResult(ImpPayload payload, DecodeError error) {
            this.payload = payload;
            this.error = error;
        }
    }

    private static boolean isInt32(double d) {
        return Double.isFinite(d) && Math.floor(d) == d && d >= -2147483648.0 && d <= 2147483647.0;
    }

    @SuppressWarnings("unchecked")
    private static ImpResult decodePayloadImp(Object root) {
        if (!(root instanceof Map<?, ?> rawMap)) {
            return new ImpResult(null, new ErrType("Object"));
        }
        Map<String, Object> m = (Map<String, Object>) rawMap;

        // 1. events
        if (!m.containsKey("events")) {
            return new ImpResult(null, new ErrKey("events", new ErrMissing()));
        }
        Object rawEventsObj = m.get("events");
        if (!(rawEventsObj instanceof List<?> rawEvents)) {
            return new ImpResult(null, new ErrKey("events", new ErrType("Array")));
        }
        int evLen = rawEvents.size();
        ImpEvent[] events = new ImpEvent[evLen];
        for (int i = 0; i < evLen; i++) {
            Object eo = rawEvents.get(i);
            if (!(eo instanceof Map<?, ?> emRaw)) {
                return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrType("Object")))));
            }
            Map<String, Object> em = (Map<String, Object>) emRaw;
            if (!em.containsKey("tag")) {
                return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("tag", new ErrMissing())))));
            }
            Object tagObj = em.get("tag");
            if (!(tagObj instanceof String tag)) {
                return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("tag", new ErrType("String"))))));
            }
            ImpEvent ev = new ImpEvent();
            if ("view".equals(tag)) {
                ev.isPurchase = false;
                if (!em.containsKey("path")) {
                    return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("path", new ErrMissing())))));
                }
                Object pathObj = em.get("path");
                if (!(pathObj instanceof String path)) {
                    return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("path", new ErrType("String"))))));
                }
                ev.path = path;
                Object durObj = em.get("duration");
                if (durObj != null) {
                    if (!(durObj instanceof Number num)) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("duration", new ErrType("Number"))))));
                    }
                    double d = num.doubleValue();
                    if (!isInt32(d)) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("duration", new ErrType("Integer"))))));
                    }
                    ev.duration = (int) d;
                }
            } else if ("purchase".equals(tag)) {
                ev.isPurchase = true;
                if (!em.containsKey("orderId")) {
                    return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("orderId", new ErrMissing())))));
                }
                Object oidObj = em.get("orderId");
                if (!(oidObj instanceof Number oidNum)) {
                    return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("orderId", new ErrType("Number"))))));
                }
                double oidD = oidNum.doubleValue();
                if (!isInt32(oidD)) {
                    return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("orderId", new ErrType("Integer"))))));
                }
                ev.orderId = (int) oidD;
                if (!em.containsKey("items")) {
                    return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrMissing())))));
                }
                Object rawItemsObj = em.get("items");
                if (!(rawItemsObj instanceof List<?> rawItems)) {
                    return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrType("Array"))))));
                }
                int itLen = rawItems.size();
                ImpItem[] items = new ImpItem[itLen];
                for (int j = 0; j < itLen; j++) {
                    Object io = rawItems.get(j);
                    if (!(io instanceof Map<?, ?> imRaw)) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrType("Object"))))))));
                    }
                    Map<String, Object> im = (Map<String, Object>) imRaw;
                    if (!im.containsKey("price")) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrKey("price", new ErrMissing()))))))));
                    }
                    Object priceObj = im.get("price");
                    if (!(priceObj instanceof Number pNum) || !Double.isFinite(pNum.doubleValue())) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrKey("price", new ErrType("Number")))))))));
                    }
                    if (!im.containsKey("quantity")) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrKey("quantity", new ErrMissing()))))))));
                    }
                    Object qtyObj = im.get("quantity");
                    if (!(qtyObj instanceof Number qNum)) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrKey("quantity", new ErrType("Number")))))))));
                    }
                    double qd = qNum.doubleValue();
                    if (!isInt32(qd)) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrKey("quantity", new ErrType("Integer")))))))));
                    }
                    if (!im.containsKey("sku")) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrKey("sku", new ErrMissing()))))))));
                    }
                    Object skuObj = im.get("sku");
                    if (!(skuObj instanceof String sku)) {
                        return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrKey("items", new ErrNamed("Array", new ErrIndex(j, new ErrKey("sku", new ErrType("String")))))))));
                    }
                    ImpItem item = new ImpItem();
                    item.sku = sku;
                    item.quantity = (int) qd;
                    item.price = pNum.doubleValue();
                    items[j] = item;
                }
                ev.items = items;
            } else {
                return new ImpResult(null, new ErrKey("events", new ErrNamed("Array", new ErrIndex(i, new ErrType("Event tag")))));
            }
            events[i] = ev;
        }

        // 2. next (optional)
        String next = null;
        Object nextObj = m.get("next");
        if (nextObj != null) {
            if (!(nextObj instanceof String ns)) {
                return new ImpResult(null, new ErrKey("next", new ErrType("String")));
            }
            next = ns;
        }

        // 3. users
        if (!m.containsKey("users")) {
            return new ImpResult(null, new ErrKey("users", new ErrMissing()));
        }
        Object rawUsersObj = m.get("users");
        if (!(rawUsersObj instanceof List<?> rawUsers)) {
            return new ImpResult(null, new ErrKey("users", new ErrType("Array")));
        }
        int uLen = rawUsers.size();
        ImpUser[] users = new ImpUser[uLen];
        for (int i = 0; i < uLen; i++) {
            Object uo = rawUsers.get(i);
            if (!(uo instanceof Map<?, ?> umRaw)) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrType("Object")))));
            }
            Map<String, Object> um = (Map<String, Object>) umRaw;
            if (!um.containsKey("active")) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("active", new ErrMissing())))));
            }
            Object actObj = um.get("active");
            if (!(actObj instanceof Boolean active)) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("active", new ErrType("Boolean"))))));
            }
            if (!um.containsKey("id")) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("id", new ErrMissing())))));
            }
            Object idObj = um.get("id");
            if (!(idObj instanceof Number idNum)) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("id", new ErrType("Number"))))));
            }
            double idD = idNum.doubleValue();
            if (!isInt32(idD)) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("id", new ErrType("Integer"))))));
            }
            if (!um.containsKey("name")) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("name", new ErrMissing())))));
            }
            Object nameObj = um.get("name");
            if (!(nameObj instanceof String name)) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("name", new ErrType("String"))))));
            }
            ImpProfile profile = null;
            Object profObj = um.get("profile");
            if (profObj != null) {
                if (!(profObj instanceof Map<?, ?> pmRaw)) {
                    return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("profile", new ErrType("Object"))))));
                }
                Map<String, Object> pm = (Map<String, Object>) pmRaw;
                if (!pm.containsKey("city")) {
                    return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("profile", new ErrKey("city", new ErrMissing()))))));
                }
                Object cityObj = pm.get("city");
                if (!(cityObj instanceof String city)) {
                    return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("profile", new ErrKey("city", new ErrType("String")))))));
                }
                String note = null;
                Object noteObj = pm.get("note");
                if (noteObj != null) {
                    if (!(noteObj instanceof String ns)) {
                        return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("profile", new ErrKey("note", new ErrType("String")))))));
                    }
                    note = ns;
                }
                if (!pm.containsKey("scores")) {
                    return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("profile", new ErrKey("scores", new ErrMissing()))))));
                }
                Object rawScoresObj = pm.get("scores");
                if (!(rawScoresObj instanceof List<?> rawScores)) {
                    return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("profile", new ErrKey("scores", new ErrType("Array")))))));
                }
                int sLen = rawScores.size();
                double[] scores = new double[sLen];
                for (int j = 0; j < sLen; j++) {
                    Object so = rawScores.get(j);
                    if (!(so instanceof Number sn) || !Double.isFinite(sn.doubleValue())) {
                        return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("profile", new ErrKey("scores", new ErrNamed("Array", new ErrIndex(j, new ErrType("Number")))))))));
                    }
                    scores[j] = sn.doubleValue();
                }
                profile = new ImpProfile();
                profile.city = city;
                profile.note = note;
                profile.scores = scores;
            }
            if (!um.containsKey("tags")) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("tags", new ErrMissing())))));
            }
            Object rawTagsObj = um.get("tags");
            if (!(rawTagsObj instanceof List<?> rawTags)) {
                return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("tags", new ErrType("Array"))))));
            }
            int tLen = rawTags.size();
            String[] tags = new String[tLen];
            for (int j = 0; j < tLen; j++) {
                Object to = rawTags.get(j);
                if (!(to instanceof String ts)) {
                    return new ImpResult(null, new ErrKey("users", new ErrNamed("Array", new ErrIndex(i, new ErrKey("tags", new ErrNamed("Array", new ErrIndex(j, new ErrType("String"))))))));
                }
                tags[j] = ts;
            }
            ImpUser user = new ImpUser();
            user.id = (int) idD;
            user.name = name;
            user.active = active;
            user.profile = profile;
            user.tags = tags;
            users[i] = user;
        }

        // 4. version
        if (!m.containsKey("version")) {
            return new ImpResult(null, new ErrKey("version", new ErrMissing()));
        }
        Object verObj = m.get("version");
        if (!(verObj instanceof Number verNum)) {
            return new ImpResult(null, new ErrKey("version", new ErrType("Number")));
        }
        double verD = verNum.doubleValue();
        if (!isInt32(verD)) {
            return new ImpResult(null, new ErrKey("version", new ErrType("Integer")));
        }

        ImpPayload p = new ImpPayload();
        p.version = (int) verD;
        p.next = next;
        p.users = users;
        p.events = events;
        return new ImpResult(p, null);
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
            List<JsonVal> items = new ArrayList<>();
            skipWs();
            if (pos < len && s.charAt(pos) == ']') {
                pos++;
                return new JArr(List.of());
            }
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
            Map<String, JsonVal> map = new HashMap<>(8);
            skipWs();
            if (pos < len && s.charAt(pos) == '}') {
                pos++;
                return new JObj(Map.of());
            }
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
            ArrayList<Object> items = new ArrayList<>();
            skipWs();
            if (pos < len && buf[pos] == ']') {
                pos++;
                return items;
            }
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
            HashMap<String, Object> map = new HashMap<>(8);
            skipWs();
            if (pos < len && buf[pos] == '}') {
                pos++;
                return map;
            }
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
    // Canonical JSON writer & SHA-256 hashing (identical to JsonDecoding.java)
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

    private static void writeFpPayload(StringBuilder out, FpPayload p) {
        // Alphabetical keys: events, next, users, version
        out.append("{\"events\":[");
        for (int i = 0; i < p.events().size(); i++) {
            if (i > 0) out.append(',');
            FpEvent ev = p.events().get(i);
            if (ev instanceof FpView v) {
                // Alphabetical: duration, path, tag
                out.append("{\"duration\":");
                if (v.duration().isPresent()) out.append(v.duration().get());
                else out.append("null");
                out.append(",\"path\":");
                writeString(out, v.path(), true);
                out.append(",\"tag\":\"view\"}");
            } else if (ev instanceof FpPurchase pr) {
                // Alphabetical: items, orderId, tag
                out.append("{\"items\":[");
                for (int j = 0; j < pr.items().size(); j++) {
                    if (j > 0) out.append(',');
                    FpItem it = pr.items().get(j);
                    // Alphabetical: price, quantity, sku
                    out.append("{\"price\":");
                    writeNumber(out, it.price());
                    out.append(",\"quantity\":").append(it.quantity()).append(",\"sku\":");
                    writeString(out, it.sku(), true);
                    out.append('}');
                }
                out.append("],\"orderId\":").append(pr.orderId()).append(",\"tag\":\"purchase\"}");
            }
        }
        out.append("],\"next\":");
        if (p.next().isPresent()) writeString(out, p.next().get(), true);
        else out.append("null");
        out.append(",\"users\":[");
        for (int i = 0; i < p.users().size(); i++) {
            if (i > 0) out.append(',');
            FpUser u = p.users().get(i);
            // Alphabetical: active, id, name, profile, tags
            out.append("{\"active\":").append(u.active() ? "true" : "false")
                .append(",\"id\":").append(u.id())
                .append(",\"name\":");
            writeString(out, u.name(), true);
            out.append(",\"profile\":");
            if (u.profile().isPresent()) {
                FpProfile pr = u.profile().get();
                // Alphabetical: city, note, scores
                out.append("{\"city\":");
                writeString(out, pr.city(), true);
                out.append(",\"note\":");
                if (pr.note().isPresent()) writeString(out, pr.note().get(), true);
                else out.append("null");
                out.append(",\"scores\":[");
                for (int j = 0; j < pr.scores().size(); j++) {
                    if (j > 0) out.append(',');
                    writeNumber(out, pr.scores().get(j));
                }
                out.append("]}");
            } else {
                out.append("null");
            }
            out.append(",\"tags\":[");
            for (int j = 0; j < u.tags().size(); j++) {
                if (j > 0) out.append(',');
                writeString(out, u.tags().get(j), true);
            }
            out.append("]}");
        }
        out.append("],\"version\":").append(p.version()).append('}');
    }

    private static void writeImpPayload(StringBuilder out, ImpPayload p) {
        out.append("{\"events\":[");
        for (int i = 0; i < p.events.length; i++) {
            if (i > 0) out.append(',');
            ImpEvent ev = p.events[i];
            if (!ev.isPurchase) {
                out.append("{\"duration\":");
                if (ev.duration != null) out.append(ev.duration.intValue());
                else out.append("null");
                out.append(",\"path\":");
                writeString(out, ev.path, true);
                out.append(",\"tag\":\"view\"}");
            } else {
                out.append("{\"items\":[");
                for (int j = 0; j < ev.items.length; j++) {
                    if (j > 0) out.append(',');
                    ImpItem it = ev.items[j];
                    out.append("{\"price\":");
                    writeNumber(out, it.price);
                    out.append(",\"quantity\":").append(it.quantity).append(",\"sku\":");
                    writeString(out, it.sku, true);
                    out.append('}');
                }
                out.append("],\"orderId\":").append(ev.orderId).append(",\"tag\":\"purchase\"}");
            }
        }
        out.append("],\"next\":");
        if (p.next != null) writeString(out, p.next, true);
        else out.append("null");
        out.append(",\"users\":[");
        for (int i = 0; i < p.users.length; i++) {
            if (i > 0) out.append(',');
            ImpUser u = p.users[i];
            out.append("{\"active\":").append(u.active ? "true" : "false")
                .append(",\"id\":").append(u.id)
                .append(",\"name\":");
            writeString(out, u.name, true);
            out.append(",\"profile\":");
            if (u.profile != null) {
                ImpProfile pr = u.profile;
                out.append("{\"city\":");
                writeString(out, pr.city, true);
                out.append(",\"note\":");
                if (pr.note != null) writeString(out, pr.note, true);
                else out.append("null");
                out.append(",\"scores\":[");
                for (int j = 0; j < pr.scores.length; j++) {
                    if (j > 0) out.append(',');
                    writeNumber(out, pr.scores[j]);
                }
                out.append("]}");
            } else {
                out.append("null");
            }
            out.append(",\"tags\":[");
            for (int j = 0; j < u.tags.length; j++) {
                if (j > 0) out.append(',');
                writeString(out, u.tags[j], true);
            }
            out.append("]}");
        }
        out.append("],\"version\":").append(p.version).append('}');
    }

    private static String fingerprintFp(Either<DecodeError, FpPayload> res) throws Exception {
        StringBuilder sb = new StringBuilder(256);
        if (res instanceof Left<DecodeError, FpPayload> l) {
            sb.append("{\"error\":");
            writeString(sb, printError(l.error()), true);
            sb.append('}');
        } else {
            sb.append("{\"value\":");
            writeFpPayload(sb, ((Right<DecodeError, FpPayload>) res).value());
            sb.append('}');
        }
        return sha256(sb.toString());
    }

    private static String fingerprintImp(ImpResult res) throws Exception {
        StringBuilder sb = new StringBuilder(256);
        if (res.error != null) {
            sb.append("{\"error\":");
            writeString(sb, printError(res.error), true);
            sb.append('}');
        } else {
            sb.append("{\"value\":");
            writeImpPayload(sb, res.payload);
            sb.append('}');
        }
        return sha256(sb.toString());
    }

    private static String hashGenericJson(Object val, boolean fpMode) throws Exception {
        StringBuilder sb = new StringBuilder(256);
        if (fpMode) {
            writeJsonVal(sb, (JsonVal) val);
        } else {
            writeGeneric(sb, val, true);
        }
        return sha256(sb.toString());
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

    private static Path resolveCorpusPath() {
        String envPath = System.getenv("DIAG_CORPUS");
        if (envPath != null && !envPath.isEmpty()) {
            return Paths.get(envPath);
        }
        Path[] candidates = {
            Paths.get("test/fixtures/json-decoding/corpus.json"),
            Paths.get("../../../test/fixtures/json-decoding/corpus.json")
        };
        for (Path p : candidates) {
            if (Files.isRegularFile(p)) return p;
        }
        throw new IllegalStateException("DIAG_CORPUS is not set and test/fixtures/json-decoding/corpus.json was not found");
    }

    @SuppressWarnings("unchecked")
    public static void main(String[] args) throws Exception {
        String mode = args.length > 0 ? args[0] : "ffi";
        if (!"ffi".equals(mode) && !"fficc".equals(mode)) {
            System.err.println("Usage: java JavaDec <ffi|fficc>");
            System.exit(1);
        }
        boolean fpMode = "ffi".equals(mode);

        String rawCorpus = Files.readString(resolveCorpusPath(), StandardCharsets.UTF_8);
        List<Object> entries = (List<Object>) new ImpJsonParser(rawCorpus).parse();
        int n = entries.size();
        String[] names = new String[n];
        String[] texts = new String[n];
        List<Integer> timedIndices = new ArrayList<>();

        for (int i = 0; i < n; i++) {
            Map<String, Object> entry = (Map<String, Object>) entries.get(i);
            names[i] = (String) entry.get("name");
            texts[i] = (String) entry.get("contents");
            if (Boolean.TRUE.equals(entry.get("benchmark"))) {
                timedIndices.add(i);
            }
        }
        if (timedIndices.isEmpty()) {
            throw new IllegalStateException("No timed cases");
        }

        Object[] parsed = new Object[n];
        String[] expectedJson = new String[n];
        String[] expectedAst = new String[n];
        for (int i = 0; i < n; i++) {
            if (fpMode) {
                JsonVal p = new FpJsonParser(texts[i]).parse();
                parsed[i] = p;
                expectedJson[i] = hashGenericJson(p, true);
                expectedAst[i] = fingerprintFp(dPayloadFp(p));
            } else {
                Object p = new ImpJsonParser(texts[i]).parse();
                parsed[i] = p;
                expectedJson[i] = hashGenericJson(p, false);
                expectedAst[i] = fingerprintImp(decodePayloadImp(p));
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
        int m = timedIndices.size();
        for (String phase : phases) {
            List<Object> samples = new ArrayList<>();
            double best = Double.POSITIVE_INFINITY;
            for (int pass = 0; pass < 7; pass++) {
                Object[] results = new Object[m];
                long start = System.nanoTime();
                for (int slot = 0; slot < m; slot++) {
                    int idx = timedIndices.get(slot);
                    Object res;
                    if ("parse".equals(phase)) {
                        res = fpMode ? new FpJsonParser(texts[idx]).parse() : new ImpJsonParser(texts[idx]).parse();
                    } else if ("decode".equals(phase)) {
                        res = fpMode ? dPayloadFp((JsonVal) parsed[idx]) : decodePayloadImp(parsed[idx]);
                    } else if ("combined".equals(phase)) {
                        res = fpMode
                            ? dPayloadFp(new FpJsonParser(texts[idx]).parse())
                            : decodePayloadImp(new ImpJsonParser(texts[idx]).parse());
                    } else {
                        throw new IllegalArgumentException("Unknown phase: " + phase);
                    }
                    results[slot] = res;
                    diagnosticSink = res;
                }
                double elapsedUs = (System.nanoTime() - start) / 1000.0;
                for (int slot = 0; slot < m; slot++) {
                    int idx = timedIndices.get(slot);
                    String got;
                    String exp;
                    if ("parse".equals(phase)) {
                        got = hashGenericJson(results[slot], fpMode);
                        exp = expectedJson[idx];
                    } else {
                        got = fpMode
                            ? fingerprintFp((Either<DecodeError, FpPayload>) results[slot])
                            : fingerprintImp((ImpResult) results[slot]);
                        exp = expectedAst[idx];
                    }
                    if (!got.equals(exp)) {
                        throw new IllegalStateException("Unstable " + phase + " output for " + names[idx]);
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
        report.put("timed_cases", (double) m);
        report.put("names", List.of(names));
        report.put("fingerprints", List.of(expectedAst));
        report.put("json_fingerprints", List.of(expectedJson));
        report.put("phases", phaseReports);
        report.put("java", System.getProperty("java.version"));

        StringBuilder out = new StringBuilder(4096);
        writeGeneric(out, report, false);
        System.out.println(out.toString());
    }
}
