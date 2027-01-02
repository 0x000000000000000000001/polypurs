using System;

namespace Test.EffectRefWrite10000FFICheatcode;

public static class FFI
{
    private sealed class RefCell
    {
        public int Value;
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            var cell = new RefCell();
            for (int i = 1; i <= count; i++) cell.Value = i;
            return cell.Value;
        };
    }
}
