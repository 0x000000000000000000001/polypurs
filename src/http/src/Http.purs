module Http
  ( Item
  , Response
  , Route(..)
  , computeWork
  , formatQuarterNumber
  , handleRoute
  , makeItem
  , matchRoute
  , renderItemJson
  ) where

import Prelude

import Data.Int (floor, fromString, toNumber)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU

type Item =
  { id :: Int
  , sku :: String
  , price :: Number
  , inStock :: Boolean
  }

type Response =
  { status :: Int
  , contentType :: String
  , contentLength :: String
  , body :: String
  }

data Route
  = RouteRoot
  | RoutePing
  | RouteJson
  | RouteItem Int
  | RouteCompute Int
  | RouteEcho String
  | RouteMethodNotAllowed
  | RouteNotFound

respRoot :: Response
respRoot =
  { status: 200
  , contentType: "text/plain"
  , contentLength: "2"
  , body: "ok"
  }

respPing :: Response
respPing =
  { status: 200
  , contentType: "text/plain"
  , contentLength: "4"
  , body: "pong"
  }

respJson :: Response
respJson =
  { status: 200
  , contentType: "application/json"
  , contentLength: "31"
  , body: "{\"ok\":true,\"lang\":\"purescript\"}"
  }

respNotFound :: Response
respNotFound =
  { status: 404
  , contentType: "text/plain"
  , contentLength: "9"
  , body: "not found"
  }

respMethodNotAllowed :: Response
respMethodNotAllowed =
  { status: 405
  , contentType: "text/plain"
  , contentLength: "18"
  , body: "method not allowed"
  }

-- | Typed mixed-payload record (Int, String, exact binary-fraction Number, Boolean).
makeItem :: Int -> Item
makeItem itemId =
  let
    safeId = if itemId < 0 then 0 else itemId
    base = toNumber (safeId `mod` 100) + 0.5
  in
    { id: safeId
    , sku: "item-" <> show safeId
    , price: base * 1.5
    , inStock: (safeId `mod` 2) == 0
    }

formatQuarterNumber :: Number -> String
formatQuarterNumber x =
  let
    q = floor (x * 4.0)
    whole = q / 4
    cents = (q `mod` 4) * 25
    frac = if cents == 0 then "00" else show cents
  in
    show whole <> "." <> frac

renderItemJson :: Item -> String
renderItemJson item =
  "{\"id\":" <> show item.id
    <> ",\"sku\":\""
    <> item.sku
    <> "\",\"price\":"
    <> formatQuarterNumber item.price
    <> ",\"inStock\":"
    <> (if item.inStock then "true" else "false")
    <> "}"

-- | Pure tail-recursive PureScript workload (safe within signed 32-bit Int).
computeWork :: Int -> Int
computeWork n = go 0 1
  where
  limit = if n < 0 then 0 else if n > 1000000 then 1000000 else n

  go :: Int -> Int -> Int
  go i acc
    | i >= limit = acc
    | otherwise = go (i + 1) ((acc * 31 + i * 17 + 13) `mod` 65521)

matchRoute :: String -> String -> Route
matchRoute method path
  | method /= "GET" = RouteMethodNotAllowed
  | path == "/" = RouteRoot
  | path == "/ping" = RoutePing
  | path == "/json" = RouteJson
  | CU.take 6 path == "/item/" =
      case fromString (CU.drop 6 path) of
        Just itemId -> RouteItem itemId
        Nothing -> RouteNotFound
  | CU.take 9 path == "/compute/" =
      case fromString (CU.drop 9 path) of
        Just n -> RouteCompute n
        Nothing -> RouteNotFound
  | CU.take 6 path == "/echo/" = RouteEcho (CU.drop 6 path)
  | otherwise = RouteNotFound

handleRoute :: String -> String -> Response
handleRoute method url = case matchRoute method url of
  RouteRoot -> respRoot
  RoutePing -> respPing
  RouteJson -> respJson
  RouteItem itemId ->
    let
      body = renderItemJson (makeItem itemId)
    in
      { status: 200
      , contentType: "application/json"
      , contentLength: show (CU.length body)
      , body
      }
  RouteCompute n ->
    let
      body = show (computeWork n)
    in
      { status: 200
      , contentType: "text/plain"
      , contentLength: show (CU.length body)
      , body
      }
  RouteEcho msg ->
    { status: 200
    , contentType: "text/plain"
    , contentLength: show (CU.length msg)
    , body: msg
    }
  RouteMethodNotAllowed -> respMethodNotAllowed
  RouteNotFound -> respNotFound
