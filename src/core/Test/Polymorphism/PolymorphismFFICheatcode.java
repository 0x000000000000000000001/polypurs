package ffi.Test.Polymorphism;

public final class PolymorphismFFICheatcodeFfi {
    private PolymorphismFFICheatcodeFfi() {}

    private interface Monoidish {
        int mempty();
        int mappend(int left, int right);
    }

    private static final class IntMonoidish implements Monoidish {
        @Override
        public int mempty() {
            return 1;
        }

        @Override
        public int mappend(int left, int right) {
            return left + right;
        }
    }

    public static int runPolymorphismFFICheatcode(int count) {
        int result = 0;
        Monoidish dictionary = new IntMonoidish();
        for (int i = 0; i < count; i++) {
            result = dictionary.mappend(result, dictionary.mempty());
        }
        return result;
    }
}
