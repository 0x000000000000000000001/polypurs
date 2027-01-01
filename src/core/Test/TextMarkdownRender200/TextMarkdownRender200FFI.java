package ffi.Test.TextMarkdownRender200;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

// FP-style native Java implementation (ADT parser and HTML renderer); fixtures are prepared once in makeAction.
public final class TextMarkdownRender200FFIFfi {
    private TextMarkdownRender200FFIFfi() {}

    private sealed interface Inline permits Plain, Code, Bold {}

    private record Plain(String text) implements Inline {}
    private record Code(String text) implements Inline {}
    private record Bold(String text) implements Inline {}

    private sealed interface Block permits Heading, ListItem, Paragraph {}

    private record Heading(int level, List<Inline> inlines) implements Block {}
    private record ListItem(List<Inline> inlines) implements Block {}
    private record Paragraph(List<Inline> inlines) implements Block {}

    private static List<Inline> flush(StringBuilder buf, List<Inline> acc) {
        if (buf.length() > 0) {
            acc.add(new Plain(buf.toString()));
        }
        return acc;
    }

    private static int findChar(String s, char ch, int start) {
        int idx = s.indexOf(ch, start);
        return idx < 0 ? s.length() : idx;
    }

    private static List<Inline> parseInlines(String s) {
        return parseInlinesGo(s, 0, s.length(), new StringBuilder(), new ArrayList<>());
    }

    private static List<Inline> parseInlinesGo(
        String s, int i, int n, StringBuilder buf, List<Inline> acc
    ) {
        if (i >= n) {
            return flush(buf, acc);
        }
        char c = s.charAt(i);
        if (c == '`') {
            int end = findChar(s, '`', i + 1);
            List<Inline> nextAcc = flush(buf, acc);
            int sliceEnd = Math.min(end, n);
            int sliceStart = Math.min(i + 1, sliceEnd);
            nextAcc.add(new Code(s.substring(sliceStart, sliceEnd)));
            return parseInlinesGo(s, end + 1, n, new StringBuilder(), nextAcc);
        }
        if (c == '*' && i + 1 < n && s.charAt(i + 1) == '*') {
            int end = findChar(s, '*', i + 2);
            List<Inline> nextAcc = flush(buf, acc);
            int sliceEnd = Math.min(end, n);
            int sliceStart = Math.min(i + 2, sliceEnd);
            nextAcc.add(new Bold(s.substring(sliceStart, sliceEnd)));
            return parseInlinesGo(s, end + 2, n, new StringBuilder(), nextAcc);
        }
        buf.append(c);
        return parseInlinesGo(s, i + 1, n, buf, acc);
    }

    private static Block parseLine(String line) {
        if (line.startsWith("###")) {
            String rest = line.length() > 4 ? line.substring(4) : "";
            return new Heading(3, parseInlines(rest));
        }
        if (line.startsWith("##")) {
            String rest = line.length() > 3 ? line.substring(3) : "";
            return new Heading(2, parseInlines(rest));
        }
        if (line.startsWith("#")) {
            String rest = line.length() > 2 ? line.substring(2) : "";
            return new Heading(1, parseInlines(rest));
        }
        if (line.startsWith("- ")) {
            return new ListItem(parseInlines(line.substring(2)));
        }
        return new Paragraph(parseInlines(line));
    }

    private static String renderInline(Inline inl) {
        if (inl instanceof Plain p) {
            return p.text();
        }
        if (inl instanceof Code c) {
            return "<code>" + c.text() + "</code>";
        }
        Bold b = (Bold) inl;
        return "<strong>" + b.text() + "</strong>";
    }

    private static String renderBlock(Block blk) {
        if (blk instanceof Heading h) {
            String body = h.inlines().stream()
                .map(TextMarkdownRender200FFIFfi::renderInline)
                .collect(Collectors.joining());
            return "<h" + h.level() + ">" + body + "</h" + h.level() + ">";
        }
        if (blk instanceof ListItem li) {
            String body = li.inlines().stream()
                .map(TextMarkdownRender200FFIFfi::renderInline)
                .collect(Collectors.joining());
            return "<li>" + body + "</li>";
        }
        Paragraph p = (Paragraph) blk;
        String body = p.inlines().stream()
            .map(TextMarkdownRender200FFIFfi::renderInline)
            .collect(Collectors.joining());
        return "<p>" + body + "</p>";
    }

    private static long hashStr(String s) {
        long acc = 0L;
        for (int i = 0, len = s.length(); i < len; i++) {
            acc = (acc * 31L + s.charAt(i)) % 1_000_003L;
        }
        return acc;
    }

    private static String mkDoc(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> switch (i % 5) {
                case 0 -> "# Section " + i + " with `code_" + i + "`";
                case 1 -> "## Sub **bold" + i + "** item";
                case 2 -> "- bullet `k" + i + "` and **val" + i + "**";
                case 3 -> "### Note " + i;
                default -> "Plain text line " + i + " with `inline` and **emphasis** end.";
            })
            .collect(Collectors.joining("\n"));
    }

    private static int run(String doc, int maxLines) {
        if (doc.isEmpty() || maxLines <= 0) {
            return 0;
        }
        String[] lines = doc.split("\n", -1);
        int limit = Math.min(maxLines, lines.length);
        String html = IntStream.range(0, limit)
            .mapToObj(i -> renderBlock(parseLine(lines[i])))
            .collect(Collectors.joining("\n"));
        return (int) (((long) html.length() * 13L + hashStr(html)) % 1_000_003L);
    }

    public static Function<Object, Object> makeAction(int size) {
        final String doc = mkDoc(Math.max(0, size));
        return arg -> {
            int count = ((Integer) arg).intValue();
            return run(doc, Math.max(0, count));
        };
    }
}
