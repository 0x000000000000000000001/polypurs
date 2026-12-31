package ffi.Test.FileOps;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.function.Supplier;

public final class FileOpsFfi {
    public static void writeFileSync(String path, String content) {
        try {
            Path target = Paths.get(path);
            Path parent = target.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            Files.writeString(target, content, StandardCharsets.UTF_8);
        } catch (IOException e) {
            throw new RuntimeException(e);
        }
    }

    public static String readFileSync(String path) {
        try {
            return Files.readString(Paths.get(path), StandardCharsets.UTF_8);
        } catch (IOException e) {
            throw new RuntimeException(e);
        }
    }

    public static void loopE(int n, Object action) {
        Supplier<?> act = (Supplier<?>) action;
        for (int i = 0; i < n; i++) {
            act.get();
        }
    }
}
