{-
  Nested {- block comments {- work cleanly -} here -}
  HTTP Router AST using tagged unions, `merge`, `showConstructor`, `toMap`,
  multi-field projection `r.{...}`, type projection `r.(T)`, and backtick labels.
-}
let Method = < Get | Post : { `content-type` : Text, maxBytes : Natural } | Redirect : Text | Health >

let Route =
      { path : Text
      , method : Method
      , auth : Bool
      , timeoutMs : Natural
      , owner : Text
      }

let PublicRoute = { path : Text, auth : Bool }

let describeMethod : Method -> Text =
      \(m : Method) ->
        let tag = showConstructor m
        let detail =
              merge
                { Get = "read-only"
                , Post = \(p : { `content-type` : Text, maxBytes : Natural }) ->
                    "body=${p.`content-type`}(${Natural/show p.maxBytes})"
                , Redirect = \(target : Text) -> "-> ${target}"
                , Health = "ok"
                }
                m
        in  "${tag}:${detail}"

let routes : List Route =
      [ { path = "/v1/users", method = Method.Get, auth = True, timeoutMs = 1500, owner = "identity" }
      , { path = "/v1/orders"
        , method = Method.Post { `content-type` = "application/json", maxBytes = 65536 }
        , auth = True
        , timeoutMs = 5000
        , owner = "commerce"
        }
      , { path = "/legacy", method = Method.Redirect "/v1/users", auth = False, timeoutMs = 500, owner = "edge" }
      , { path = "/healthz", method = Method.Health, auth = False, timeoutMs = 200, owner = "sre" }
      ]

let headers =
      toMap
        { `content-type` = "application/json"
        , `x-service` = "router-v2"
        , `cache-control` = "no-store"
        }

let emptyHeaders = toMap {=} : List { mapKey : Text, mapValue : Text }

let summarize =
      \(r : Route) ->
        let slim = r.{ path, timeoutMs }
        let pub : PublicRoute = r.(PublicRoute)
        in  { path = slim.path
            , timeoutMs = slim.timeoutMs
            , auth = pub.auth
            , desc = describeMethod r.method
            }

in  { summaries =
        List/build
          { path : Text, timeoutMs : Natural, auth : Bool, desc : Text }
          ( \(list : Type) ->
            \(cons : { path : Text, timeoutMs : Natural, auth : Bool, desc : Text } -> list -> list) ->
            \(nil : list) ->
              List/fold Route routes list (\(r : Route) -> \(acc : list) -> cons (summarize r) acc) nil
          )
    , headers = headers # emptyHeaders
    , emptyMerge = \(x : <>) -> merge {=} x : Natural
    }
