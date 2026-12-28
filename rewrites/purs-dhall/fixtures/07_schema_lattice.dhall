-- Deeply nested record schema lattice with `/\`, `//`, `//\\`, `with` paths,
-- Optional `with ?`, record punning, and 20 generated service entries.
let Tls = { enabled : Bool, minVersion : Text }
let Net = { host : Text, port : Natural, tls : Tls }
let Node = { id : Natural, net : Net, note : Optional Text }

let baseNet : Net =
      { host = "127.0.0.1"
      , port = 8080
      , tls = { enabled = False, minVersion = "1.2" }
      }

let harden =
      \(n : Node) ->
        let n1 = n with net.tls.enabled = True with net.tls.minVersion = "1.3"
        let n2 = n1 with note = (n1.note with ? = "hardened")
        in  n2

let makeNode =
      \(i : Natural) ->
        let host = "svc-${Natural/show i}.internal"
        let port = 8000 + i
        let tls = { enabled = Natural/even i, minVersion = "1.2" }
        let net : Net = { host, port, tls }
        let raw : Node =
              { id = i
              , net = baseNet // net
              , note = if Natural/even i then Some "initial" else None Text
              }
        in  if Natural/odd i then harden raw else raw

let nodes : List Node =
      List/build
        Node
        ( \(list : Type) ->
          \(cons : Node -> list -> list) ->
          \(nil : list) ->
            let St = { k : Natural, acc : list }
            let step = \(s : St) -> { k = s.k + 1, acc = cons (makeNode s.k) s.acc }
            in  (Natural/fold 20 St step { k = 0, acc = nil }).acc
        )

let deepA = { a.b.c = 1, a.b.d = 2, a.e = True }
let deepB = { a.b.f = 3, a.g = "ok" }
let deepMerged = deepA /\ deepB

let MergedSchema = { a : { x : Natural } } //\\ { a : { y : Text }, b : Bool }
let mergedSample : MergedSchema = { a = { x = 10, y = "hi" }, b = True }
let schemaCheck =
      assert :
        (mergedSample : { a : { x : Natural, y : Text }, b : Bool })
        ===
        { a.x = 10, a.y = "hi", b = True }

in  { nodes = nodes
    , deepMerged = deepMerged
    , schemaCheck = schemaCheck
    , tlsEnabledCount =
        List/fold
          Node
          nodes
          Natural
          (\(n : Node) -> \(acc : Natural) -> if n.net.tls.enabled then acc + 1 else acc)
          0
    }
