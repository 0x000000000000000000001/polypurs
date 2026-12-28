-- Polymorphic & dependent types, System F-omega, shadowed De Bruijn vars,
-- eta-equivalence and beta-equivalence `assert` proofs, and canonical alpha-normalization.
let Id : forall (a : Type) -> a -> a =
      \(a : Type) -> \(x : a) -> x

let Const : forall (a : Type) -> forall (b : Type) -> a -> b -> a =
      \(a : Type) -> \(b : Type) -> \(x : a) -> \(y : b) -> x

let Compose :
      forall (a : Type) ->
      forall (b : Type) ->
      forall (c : Type) ->
      (b -> c) ->
      (a -> b) ->
      a ->
      c =
      \(a : Type) ->
      \(b : Type) ->
      \(c : Type) ->
      \(g : b -> c) ->
      \(f : a -> b) ->
      \(x : a) ->
        g (f x)

let CBool : Type = forall (r : Type) -> r -> r -> r
let cTrue : CBool = \(r : Type) -> \(t : r) -> \(f : r) -> t
let cFalse : CBool = \(r : Type) -> \(t : r) -> \(f : r) -> f
let cAnd : CBool -> CBool -> CBool =
      \(p : CBool) -> \(q : CBool) -> p CBool q cFalse
let cNot : CBool -> CBool =
      \(p : CBool) -> \(r : Type) -> \(t : r) -> \(f : r) -> p r f t

let CPair : Type -> Type -> Type =
      \(a : Type) -> \(b : Type) -> forall (r : Type) -> (a -> b -> r) -> r
let mkPair : forall (a : Type) -> forall (b : Type) -> a -> b -> CPair a b =
      \(a : Type) -> \(b : Type) -> \(x : a) -> \(y : b) -> \(r : Type) -> \(k : a -> b -> r) -> k x y
let fstPair : forall (a : Type) -> forall (b : Type) -> CPair a b -> a =
      \(a : Type) -> \(b : Type) -> \(p : CPair a b) -> p a (Const a b)

-- Shadowed variable & De Bruijn index test
let shadowTest : Natural =
      let x = 10
      let x = 20
      let x = 30
      in  x + x@1 + x@2

-- Eta-equivalence & beta-equivalence proofs
let proofEta =
      assert :
        (\(f : Natural -> Natural) -> \(x : Natural) -> f x)
        ===
        (\(g : Natural -> Natural) -> g)

let proofChurch =
      assert : cAnd cTrue (cNot cFalse) Bool True False === True

let proofCompose =
      assert :
        Compose Natural Natural Natural (\(n : Natural) -> n * 2) (\(n : Natural) -> n + 3) 7
        ===
        20

let proofPair =
      assert : fstPair Natural Text (mkPair Natural Text 42 "ok") === 42

-- Return a polymorphic lambda so alpha-normalization renames binders to `_` / `_@n`
in  \(alpha : Type) ->
    \(beta : Type) ->
    \(fn : alpha -> beta) ->
    \(val : alpha) ->
      { result = fn val
      , shadow = shadowTest
      , idCheck = Id Natural 7
      , p1 = proofEta
      , p2 = proofChurch
      , p3 = proofCompose
      , p4 = proofPair
      }
