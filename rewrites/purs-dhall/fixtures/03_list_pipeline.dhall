-- Functional list pipeline over 32 generated records: map, filter, concatMap,
-- List/indexed, List/reverse, List/head, List/last, List/length, Text/replace, Text/show.
let map =
      \(a : Type) ->
      \(b : Type) ->
      \(f : a -> b) ->
      \(xs : List a) ->
        List/build
          b
          ( \(list : Type) ->
            \(cons : b -> list -> list) ->
            \(nil : list) ->
              List/fold a xs list (\(x : a) -> \(acc : list) -> cons (f x) acc) nil
          )

let filter =
      \(a : Type) ->
      \(p : a -> Bool) ->
      \(xs : List a) ->
        List/build
          a
          ( \(list : Type) ->
            \(cons : a -> list -> list) ->
            \(nil : list) ->
              List/fold
                a
                xs
                list
                (\(x : a) -> \(acc : list) -> if p x then cons x acc else acc)
                nil
          )

let generate =
      \(n : Natural) ->
      \(a : Type) ->
      \(f : Natural -> a) ->
        List/build
          a
          ( \(list : Type) ->
            \(cons : a -> list -> list) ->
            \(nil : list) ->
              let State = { idx : Natural, acc : list }
              let step =
                    \(s : State) ->
                      let nextIdx = Natural/subtract 1 s.idx
                      in  { idx = nextIdx, acc = cons (f nextIdx) s.acc }
              in  (Natural/fold n State step { idx = n, acc = nil }).acc
          )

let Item = { id : Natural, tag : Text, weight : Natural, active : Bool }

let items : List Item =
      generate
        32
        Item
        ( \(i : Natural) ->
            let isEv = Natural/even i
            let rawTag = if isEv then "even-item-${Natural/show i}" else "odd-item-${Natural/show i}"
            in  { id = i
                , tag = Text/replace "-" "_" rawTag
                , weight = (i + 1) * (if isEv then 3 else 5)
                , active = Natural/even (i + 1) || Natural/isZero i
                }
        )

let activeItems = filter Item (\(x : Item) -> x.active) items

let reversed = List/reverse Item activeItems

let totalWeight =
      List/fold Item reversed Natural (\(x : Item) -> \(acc : Natural) -> x.weight + acc) 0

let labels =
      map Item Text (\(x : Item) -> Text/show x.tag) reversed

let combined =
      List/fold Text labels Text (\(x : Text) -> \(acc : Text) -> x ++ "," ++ acc) ""

let doubled = activeItems # activeItems

in  { count = List/length Item items
    , activeCount = List/length Item activeItems
    , doubledCount = List/length Item doubled
    , totalWeight = totalWeight
    , first = List/head Item reversed
    , last = List/last Item reversed
    , emptyHead = List/head Natural ([] : List Natural)
    , emptyIndexed = List/indexed Natural ([] : List Natural)
    , csv = combined
    }
