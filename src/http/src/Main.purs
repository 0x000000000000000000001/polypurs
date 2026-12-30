module Main where

import Prelude

import Data.Int as Int
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)
import Http (handleRoute)
import Node.Encoding (Encoding(..))
import Node.EventEmitter (on_)
import Node.HTTP as HTTP
import Node.HTTP.IncomingMessage as IM
import Node.HTTP.OutgoingMessage as OM
import Node.HTTP.Server as Server
import Node.HTTP.ServerResponse as SR
import Node.Net.Server as NetServer
import Node.Process as Process
import Node.Stream as Stream

main :: Effect Unit
main = do
  host <- fromMaybe "127.0.0.1" <$> Process.lookupEnv "HOST"
  portStr <- Process.lookupEnv "PORT"
  let port = fromMaybe 18080 (portStr >>= Int.fromString)
  server <- HTTP.createServer
  let netServer = Server.toNetServer server
  server # on_ Server.requestH \req res -> do
    let resp = handleRoute (IM.method req) (IM.url req)
    let om = SR.toOutgoingMessage res
    let out = OM.toWriteable om
    SR.setStatusCode resp.status res
    OM.setHeader "Content-Type" resp.contentType om
    OM.setHeader "Content-Length" resp.contentLength om
    void $ Stream.writeString out UTF8 resp.body
    Stream.end out
  netServer # on_ NetServer.listeningH do
    log ("READY " <> host <> ":" <> show port)
  NetServer.listenTcp netServer { host, port }
