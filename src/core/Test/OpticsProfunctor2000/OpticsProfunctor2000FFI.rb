# frozen_string_literal: true

# FP-style native Ruby implementation (composed lenses, affines, traversals); preparation is outside the timed action.

Discount = Data.define(:tag, :val)
Price = Data.define(:base, :tax, :discount)
Item = Data.define(:sku, :qty, :price)
Meta = Data.define(:region, :priority)
Order = Data.define(:id, :meta, :has_primary, :primary, :items)
Lens = Data.define(:get, :set)

def _mk_item(i)
  m = i % 3
  disc = if m == 0
           Discount.new(2, 10 + i)
         elsif m == 1
           Discount.new(3, 5 + i)
         else
           Discount.new(0, 0)
         end
  Item.new(
    100 + i,
    (i % 5) + 1,
    Price.new(50 + i * 17, (i * 7 + 3) % 41, disc)
  )
end

def _compose_lens(outer, inner)
  Lens.new(
    ->(s) { inner.get.call(outer.get.call(s)) },
    ->(s, a) { outer.set.call(s, inner.set.call(outer.get.call(s), a)) }
  )
end

def _over_lens(lens, f, s)
  lens.set.call(s, f.call(lens.get.call(s)))
end

META_LENS = Lens.new(
  ->(o) { o.meta },
  ->(o, m) { Order.new(o.id, m, o.has_primary, o.primary, o.items) }
)

PRIORITY_LENS = Lens.new(
  ->(m) { m.priority },
  ->(m, v) { Meta.new(m.region, v) }
)

REGION_LENS = Lens.new(
  ->(m) { m.region },
  ->(m, v) { Meta.new(v, m.priority) }
)

ORDER_PRIORITY = _compose_lens(META_LENS, PRIORITY_LENS)
ORDER_REGION = _compose_lens(META_LENS, REGION_LENS)

def _primary_base_preview(o)
  o.has_primary ? o.primary.price.base : nil
end

def _primary_base_over(o, f)
  return o unless o.has_primary

  p = o.primary.price
  next_price = Price.new(f.call(p.base), p.tax, p.discount)
  next_primary = Item.new(o.primary.sku, o.primary.qty, next_price)
  Order.new(o.id, o.meta, o.has_primary, next_primary, o.items)
end

def _primary_flat_preview(o)
  if o.has_primary && o.primary.price.discount.tag == 2
    return o.primary.price.discount.val
  end

  nil
end

def _primary_flat_over(o, f)
  return o if !o.has_primary || o.primary.price.discount.tag != 2

  p = o.primary.price
  next_disc = Discount.new(2, f.call(p.discount.val))
  next_price = Price.new(p.base, p.tax, next_disc)
  next_primary = Item.new(o.primary.sku, o.primary.qty, next_price)
  Order.new(o.id, o.meta, o.has_primary, next_primary, o.items)
end

def _all_item_bases_over(o, f)
  next_items = o.items.map do |it|
    Item.new(it.sku, it.qty, Price.new(f.call(it.price.base), it.price.tax, it.price.discount))
  end.freeze
  Order.new(o.id, o.meta, o.has_primary, o.primary, next_items)
end

def _all_item_bases_fold_sum(o)
  o.items.reduce(0) { |s, it| s + it.price.base }
end

def _all_item_taxes_traverse_ok(o, f)
  next_items = []
  o.items.each do |it|
    p = it.price
    v = f.call(p.tax)
    return nil if v.nil?

    next_items << Item.new(it.sku, it.qty, Price.new(p.base, v, p.discount))
  end
  Order.new(o.id, o.meta, o.has_primary, o.primary, next_items.freeze)
end

def _all_item_qtys_fold_sum(o)
  o.items.reduce(0) { |s, it| s + it.qty }
end

def _optics_step(state, idx)
  ord_cur, acc = state
  o1 = _over_lens(ORDER_PRIORITY, ->(p) { (p + idx * 3 + 1) % 1009 }, ord_cur)
  o2 = ORDER_REGION.set.call(o1, (ORDER_PRIORITY.get.call(o1) + idx) % 97)
  reg = ORDER_REGION.get.call(o2)
  o3 = _primary_base_over(o2, ->(b) { (b + reg + 7) % 1000003 })
  o4 = _primary_flat_over(o3, ->(d) { (d + 5) % 251 })
  flat_val = _primary_flat_preview(o4)
  flat_int = flat_val.nil? ? 0 : flat_val
  o5 = _all_item_bases_over(o4, ->(b) { (b + flat_int + 1) % 1000003 })
  updated = _all_item_taxes_traverse_ok(
    o5,
    ->(t) { idx % 16 == 15 && t % 5 == 0 ? nil : (t + 1) % 503 }
  )
  o6 = updated.nil? ? o5 : updated
  base_sum = _all_item_bases_fold_sum(o6)
  qty_sum = _all_item_qtys_fold_sum(o6)
  p_base_opt = _primary_base_preview(o6)
  p_base = p_base_opt.nil? ? 0 : p_base_opt
  prio = ORDER_PRIORITY.get.call(o6)
  next_acc = (acc + base_sum + qty_sum * 3 + p_base + prio + flat_int) % 1000003
  [o6, next_acc]
end

def makeAction(_size)
  items0 = Array.new(6) { |i| _mk_item(i + 1) }.freeze
  ord0 = Order.new(42, Meta.new(7, 3), true, _mk_item(0), items0)

  ->(n) {
    _, acc = (0...n).reduce([ord0, 0]) { |state, idx| _optics_step(state, idx) }
    acc
  }
end
