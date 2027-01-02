using System;

namespace Test.EffectRefModify10000FFICheatcode;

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
            for (int i = 0; i < count; i++) cell.Value++;
            return cell.Value;
        };
    }
}
