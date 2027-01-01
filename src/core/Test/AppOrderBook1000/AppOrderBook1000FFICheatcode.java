package ffi.Test.AppOrderBook1000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class AppOrderBook1000FFICheatcodeFfi {
    private AppOrderBook1000FFICheatcodeFfi() {}

    private static final class PriceLvl {
        final int price;
        int[] q;
        int head;
        int tail;

        PriceLvl(int price) {
            this.price = price;
            this.q = new int[16];
            this.head = 0;
            this.tail = 0;
        }

        void push(int qty) {
            if (tail == q.length) {
                q = Arrays.copyOf(q, q.length * 2);
            }
            q[tail++] = qty;
        }
    }

    private static final class SideBook {
        PriceLvl[] lvls = new PriceLvl[32];
        int size = 0;

        PriceLvl findOrInsert(int price) {
            int lo = 0;
            int hi = size;
            while (lo < hi) {
                int m = (lo + hi) >>> 1;
                if (lvls[m].price < price) {
                    lo = m + 1;
                } else {
                    hi = m;
                }
            }
            if (lo < size && lvls[lo].price == price) {
                return lvls[lo];
            }
            if (size == lvls.length) {
                lvls = Arrays.copyOf(lvls, lvls.length * 2);
            }
            if (lo < size) {
                System.arraycopy(lvls, lo, lvls, lo + 1, size - lo);
            }
            PriceLvl created = new PriceLvl(price);
            lvls[lo] = created;
            size++;
            return created;
        }

        void removeFirst() {
            size--;
            if (size > 0) {
                System.arraycopy(lvls, 1, lvls, 0, size);
            }
            lvls[size] = null;
        }

        void removeLast() {
            lvls[--size] = null;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final boolean[] isBuy = new boolean[n];
        final int[] price = new int[n];
        final int[] qty = new int[n];
        for (int i = 0; i < n; i++) {
            isBuy[i] = (i % 2 == 0);
            price[i] = 95 + (i * 17 + 3) % 20;
            qty[i] = 1 + (i * 7 + 2) % 15;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), n);
            SideBook bids = new SideBook();
            SideBook asks = new SideBook();
            long vol = 0L;
            long turn = 0L;

            for (int i = 0; i < k; i++) {
                int rem = qty[i];
                int op = price[i];
                if (isBuy[i]) {
                    while (rem > 0 && asks.size > 0 && asks.lvls[0].price <= op) {
                        PriceLvl lvl = asks.lvls[0];
                        long ap = lvl.price;
                        long filled = 0L;
                        while (rem > 0 && lvl.head < lvl.tail) {
                            int q = lvl.q[lvl.head];
                            if (q <= rem) {
                                rem -= q;
                                filled += q;
                                lvl.head++;
                            } else {
                                lvl.q[lvl.head] = q - rem;
                                filled += rem;
                                rem = 0;
                            }
                        }
                        if (lvl.head >= lvl.tail) {
                            asks.removeFirst();
                        }
                        vol = (vol + filled) % 1_000_003L;
                        turn = (turn + filled * ap) % 1_000_003L;
                    }
                    if (rem > 0) {
                        bids.findOrInsert(op).push(rem);
                    }
                } else {
                    while (rem > 0 && bids.size > 0 && bids.lvls[bids.size - 1].price >= op) {
                        PriceLvl lvl = bids.lvls[bids.size - 1];
                        long bp = lvl.price;
                        long filled = 0L;
                        while (rem > 0 && lvl.head < lvl.tail) {
                            int q = lvl.q[lvl.head];
                            if (q <= rem) {
                                rem -= q;
                                filled += q;
                                lvl.head++;
                            } else {
                                lvl.q[lvl.head] = q - rem;
                                filled += rem;
                                rem = 0;
                            }
                        }
                        if (lvl.head >= lvl.tail) {
                            bids.removeLast();
                        }
                        vol = (vol + filled) % 1_000_003L;
                        turn = (turn + filled * bp) % 1_000_003L;
                    }
                    if (rem > 0) {
                        asks.findOrInsert(op).push(rem);
                    }
                }
            }

            long bc = 0L;
            for (int i = 0; i < bids.size; i++) {
                bc += bids.lvls[i].tail - bids.lvls[i].head;
            }
            long ac = 0L;
            for (int i = 0; i < asks.size; i++) {
                ac += asks.lvls[i].tail - asks.lvls[i].head;
            }
            return (int) ((turn + vol * 7L + bc * 13L + ac * 19L) % 1_000_003L);
        };
    }
}
