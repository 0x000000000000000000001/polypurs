namespace Test.StateMonadFFICheatcode;

public static class FFI
{
    public static int RunStateMonadFFICheatcode(int depth)
    {
        // The shared FFI wrapper supplies depth 60; keep the PureScript test's 20 repetitions.
        int total = 0;
        for (int i = 0; i < 20; i++)
        {
            int state = 0;
            for (int j = 0; j < depth; j++) state++;
            total += state;
        }
        return total;
    }
}
