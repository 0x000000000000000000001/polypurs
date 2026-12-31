package ffi.Test.JsonDecoding;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.function.Function;

public final class JsonDecodingFfi {
    private static volatile Object diagnosticSink;

    public static void drive(
        Function<Object, Object> parse,
        Function<Object, Object> decode,
        Function<Object, Object> decodeText,
        Function<Object, Object> encode,
        Function<Object, Object> fingerprint
    ) {
        try {
            String corpusPath = System.getenv("DIAG_CORPUS");
            if (corpusPath == null || corpusPath.isEmpty()) {
                throw new IllegalStateException("DIAG_CORPUS environment variable is not set");
            }
            String rawCorpus = Files.readString(Paths.get(corpusPath), StandardCharsets.UTF_8);
            @SuppressWarnings("unchecked")
            List<Object> entries = (List<Object>) new MiniJsonParser(rawCorpus).parse();

            int n = entries.size();
            String[] names = new String[n];
            String[] texts = new String[n];
            boolean[] benchmarkFlags = new boolean[n];
            List<Integer> timedIndices = new ArrayList<>();

            for (int i = 0; i < n; i++) {
                @SuppressWarnings("unchecked")
                Map<String, Object> entry = (Map<String, Object>) entries.get(i);
                names[i] = (String) entry.get("name");
                texts[i] = (String) entry.get("contents");
                benchmarkFlags[i] = Boolean.TRUE.equals(entry.get("benchmark"));
                if (benchmarkFlags[i]) {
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
                parsed[i] = parse.apply(texts[i]);
                expectedJson[i] = canonicalHash(texts[i]);
                Object decoded = decode.apply(parsed[i]);
                String fp = (String) fingerprint.apply(decoded);
                expectedAst[i] = canonicalHash(fp);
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
                            res = parse.apply(texts[idx]);
                        } else if ("decode".equals(phase)) {
                            res = decode.apply(parsed[idx]);
                        } else if ("combined".equals(phase)) {
                            res = decodeText.apply(texts[idx]);
                        } else {
                            throw new IllegalArgumentException("Unknown phase: " + phase);
                        }
                        results[slot] = res;
                        diagnosticSink = res;
                    }
                    double elapsedUs = (System.nanoTime() - start) / 1000.0;
                    for (int slot = 0; slot < m; slot++) {
                        int idx = timedIndices.get(slot);
                        String outJson = "parse".equals(phase)
                            ? (String) encode.apply(results[slot])
                            : (String) fingerprint.apply(results[slot]);
                        String gotHash = canonicalHash(outJson);
                        String expHash = "parse".equals(phase) ? expectedJson[idx] : expectedAst[idx];
                        if (!gotHash.equals(expHash)) {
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
            report.put("backend", "java");
            report.put("modules", (double) n);
            report.put("timed_cases", (double) m);
            report.put("names", List.of(names));
            report.put("fingerprints", List.of(expectedAst));
            report.put("json_fingerprints", List.of(expectedJson));
            report.put("phases", phaseReports);
            report.put("java", System.getProperty("java.version"));
            StringBuilder out = new StringBuilder();
            writeJson(out, report, false);
            System.out.println(out.toString());
        } catch (RuntimeException e) {
            throw e;
        } catch (Exception e) {
            throw new RuntimeException(e);
        }
    }

    private static String canonicalHash(String text) throws Exception {
        Object parsed = new MiniJsonParser(text).parse();
        StringBuilder sb = new StringBuilder(text.length());
        writeJson(sb, parsed, true);
        MessageDigest md = MessageDigest.getInstance("SHA-256");
        byte[] digest = md.digest(sb.toString().getBytes(StandardCharsets.UTF_8));
        StringBuilder hex = new StringBuilder(64);
        for (byte b : digest) {
            hex.append(Character.forDigit((b >>> 4) & 0xf, 16));
            hex.append(Character.forDigit(b & 0xf, 16));
        }
        return hex.toString();
    }

    private static void writeJson(StringBuilder out, Object value, boolean canonical) {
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
                writeJson(out, list.get(i), canonical);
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
                writeJson(out, entry.getValue(), canonical);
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
            String plain = BigDecimal.valueOf(d).stripTrailingZeros().toPlainString();
            out.append(plain);
            return;
        }
        String raw = Double.toString(d).toLowerCase();
        int eIdx = raw.indexOf('e');
        if (eIdx >= 0) {
            String mant = raw.substring(0, eIdx);
            if (mant.endsWith(".0")) {
                mant = mant.substring(0, mant.length() - 2);
            }
            String exp = raw.substring(eIdx + 1);
            if (!exp.startsWith("-") && !exp.startsWith("+")) {
                exp = "+" + exp;
            }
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
                case '<' -> {
                    if (escapeHtml) out.append("\\u003c");
                    else out.append('<');
                }
                case '>' -> {
                    if (escapeHtml) out.append("\\u003e");
                    else out.append('>');
                }
                case '&' -> {
                    if (escapeHtml) out.append("\\u0026");
                    else out.append('&');
                }
                case '\u2028' -> {
                    if (escapeHtml) out.append("\\u2028");
                    else out.append(ch);
                }
                case '\u2029' -> {
                    if (escapeHtml) out.append("\\u2029");
                    else out.append(ch);
                }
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

    private static final class MiniJsonParser {
        private final String input;
        private final int len;
        private int pos;

        MiniJsonParser(String input) {
            this.input = input;
            this.len = input.length();
        }

        Object parse() {
            Object val = parseValue();
            skipWs();
            if (pos != len) {
                throw new IllegalArgumentException("Trailing JSON token at " + pos);
            }
            return val;
        }

        private void skipWs() {
            while (pos < len) {
                char c = input.charAt(pos);
                if (c == ' ' || c == '\t' || c == '\n' || c == '\r') pos++;
                else break;
            }
        }

        private Object parseValue() {
            skipWs();
            if (pos >= len) throw new IllegalArgumentException("Unexpected EOF");
            return switch (input.charAt(pos)) {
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
            pos++;
            StringBuilder sb = new StringBuilder();
            while (pos < len) {
                char c = input.charAt(pos++);
                if (c == '"') return sb.toString();
                if (c != '\\') {
                    sb.append(c);
                    continue;
                }
                char e = input.charAt(pos++);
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
                        int code = Integer.parseInt(input, pos, pos + 4, 16);
                        pos += 4;
                        sb.append((char) code);
                    }
                    default -> throw new IllegalArgumentException("Bad escape: " + e);
                }
            }
            throw new IllegalArgumentException("Unterminated string");
        }

        private Double parseNumber() {
            int start = pos;
            if (pos < len && input.charAt(pos) == '-') pos++;
            while (pos < len) {
                char c = input.charAt(pos);
                if ((c >= '0' && c <= '9') || c == '.' || c == 'e' || c == 'E' || c == '+' || c == '-') pos++;
                else break;
            }
            return Double.parseDouble(input.substring(start, pos));
        }

        private List<Object> parseArray() {
            pos++;
            List<Object> items = new ArrayList<>();
            skipWs();
            if (pos < len && input.charAt(pos) == ']') {
                pos++;
                return items;
            }
            while (true) {
                items.add(parseValue());
                skipWs();
                char c = input.charAt(pos++);
                if (c == ']') return items;
                if (c != ',') throw new IllegalArgumentException("Expected ',' or ']'");
            }
        }

        private Map<String, Object> parseObject() {
            pos++;
            Map<String, Object> map = new LinkedHashMap<>();
            skipWs();
            if (pos < len && input.charAt(pos) == '}') {
                pos++;
                return map;
            }
            while (true) {
                skipWs();
                String key = parseString();
                skipWs();
                if (input.charAt(pos++) != ':') throw new IllegalArgumentException("Expected ':'");
                map.put(key, parseValue());
                skipWs();
                char c = input.charAt(pos++);
                if (c == '}') return map;
                if (c != ',') throw new IllegalArgumentException("Expected ',' or '}'");
            }
        }
    }
}
