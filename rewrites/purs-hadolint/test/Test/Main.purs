module Test.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Effect (Effect)
import Effect.Console as Console
import Hadolint (Config, defaultConfig, lintString, ruleCount)
import Node.Process as Process

type TestCase =
  { name :: String
  , config :: Config
  , dockerfile :: String
  , expectCodes :: Array String
  }

mkCase :: String -> Array String -> Array String -> TestCase
mkCase name lines expected =
  { name
  , config: defaultConfig
  , dockerfile: String.joinWith "\n" lines <> "\n"
  , expectCodes: expected
  }

allTests :: Array TestCase
allTests =
  [ mkCase "DL3000 relative WORKDIR"
      [ "FROM alpine:3.19", "WORKDIR relative/dir" ]
      [ "DL3000" ]
  , mkCase "DL3000 absolute & env WORKDIR ok"
      [ "FROM alpine:3.19", "WORKDIR /app", "WORKDIR $HOME" ]
      []
  , mkCase "DL3001 invalid commands"
      [ "FROM alpine:3.19", "RUN ssh host && vim /etc/hosts" ]
      [ "DL3001" ]
  , mkCase "DL3002 last USER root"
      [ "FROM alpine:3.19", "USER 1000", "USER root" ]
      [ "DL3002", "DL3066" ]
  , mkCase "DL3002 non-root after root ok"
      [ "FROM alpine:3.19", "USER root", "USER 1000" ]
      []
  , mkCase "DL3002 env expanded root"
      [ "FROM alpine:3.19", "ENV MYUSER=root", "USER $MYUSER" ]
      [ "DL3002" ]
  , mkCase "DL3003 cd in RUN"
      [ "FROM alpine:3.19", "RUN cd /tmp && echo ok" ]
      [ "DL3003" ]
  , mkCase "DL3004 sudo in RUN"
      [ "FROM alpine:3.19", "RUN sudo echo hi" ]
      [ "DL3004" ]
  , mkCase "DL3006 untagged FROM"
      [ "FROM ubuntu" ]
      [ "DL3006" ]
  , mkCase "DL3006 scratch and digest ok"
      [ "FROM scratch", "FROM alpine@sha256:abcdef" ]
      []
  , mkCase "DL3006 previous stage alias ok"
      [ "FROM alpine:3.19 AS builder", "FROM builder" ]
      []
  , mkCase "DL3007 latest tag"
      [ "FROM alpine:latest" ]
      [ "DL3007" ]
  , mkCase "DL3008+DL3009+DL3014+DL3015 apt-get"
      [ "FROM debian:12", "RUN apt-get update && apt-get install curl" ]
      [ "DL3008", "DL3009", "DL3014", "DL3015" ]
  , mkCase "apt-get clean and pinned ok"
      [ "FROM debian:12"
      , "RUN apt-get update && apt-get install -y --no-install-recommends curl=7.88.1 && rm -rf /var/lib/apt/lists/*"
      ]
      []
  , mkCase "DL3010 COPY archive and tar extract"
      [ "FROM alpine:3.19", "WORKDIR /app", "COPY app.tar.gz /app/", "RUN tar -xzf /app/app.tar.gz" ]
      [ "DL3010" ]
  , mkCase "DL3011 invalid port"
      [ "FROM alpine:3.19", "EXPOSE 70000" ]
      [ "DL3011" ]
  , mkCase "DL3012 multiple HEALTHCHECK"
      [ "FROM alpine:3.19", "HEALTHCHECK NONE", "HEALTHCHECK NONE" ]
      [ "DL3012" ]
  , mkCase "DL3013+DL3042 pip unpinned and no cache dir"
      [ "FROM python:3.12", "RUN pip install flask" ]
      [ "DL3013", "DL3042" ]
  , mkCase "pip pinned with --no-cache-dir ok"
      [ "FROM python:3.12", "RUN pip install --no-cache-dir flask==3.0.2" ]
      []
  , mkCase "DL3016 npm unpinned"
      [ "FROM node:20", "RUN npm install express" ]
      [ "DL3016" ]
  , mkCase "DL3016 npm pinned ok"
      [ "FROM node:20", "RUN npm install express@4.19.2 @types/node@20.11.0" ]
      []
  , mkCase "DL3018+DL3019 apk unpinned and no --no-cache"
      [ "FROM alpine:3.19", "RUN apk add curl" ]
      [ "DL3018", "DL3019" ]
  , mkCase "DL3020 ADD regular file"
      [ "FROM alpine:3.19", "ADD app.py /app/app.py" ]
      [ "DL3020" ]
  , mkCase "DL3020 ADD archive and url ok"
      [ "FROM alpine:3.19", "ADD app.tar.gz /app/", "ADD https://example.com/file /app/" ]
      []
  , mkCase "DL3021 COPY multi-source missing trailing slash"
      [ "FROM alpine:3.19", "WORKDIR /app", "COPY a.txt b.txt /app" ]
      [ "DL3021" ]
  , mkCase "DL3022 COPY --from unknown stage"
      [ "FROM alpine:3.19", "COPY --from=missing /a /b" ]
      [ "DL3022" ]
  , mkCase "DL3023 COPY --from self"
      [ "FROM alpine:3.19 AS app", "COPY --from=app /a /b" ]
      [ "DL3023" ]
  , mkCase "DL3024 duplicate FROM alias"
      [ "FROM alpine:3.19 AS app", "FROM alpine:3.19 AS app" ]
      [ "DL3024" ]
  , mkCase "DL3025 shell form CMD and ENTRYPOINT"
      [ "FROM alpine:3.19", "CMD echo hello", "ENTRYPOINT /bin/app" ]
      [ "DL3025", "DL3025" ]
  , mkCase "DL3027 apt instead of apt-get"
      [ "FROM debian:12", "RUN apt install -y curl" ]
      [ "DL3027" ]
  , mkCase "DL3028 gem unpinned"
      [ "FROM ruby:3.3", "RUN gem install bundler" ]
      [ "DL3028" ]
  , mkCase "DL3029 FROM --platform hardcoded"
      [ "FROM --platform=linux/amd64 alpine:3.19" ]
      [ "DL3029" ]
  , mkCase "DL3030+DL3032+DL3033 yum"
      [ "FROM rockylinux:9", "RUN yum install httpd" ]
      [ "DL3030", "DL3032", "DL3033" ]
  , mkCase "DL3038+DL3040+DL3041 dnf"
      [ "FROM fedora:40", "RUN dnf install nginx" ]
      [ "DL3038", "DL3040", "DL3041" ]
  , mkCase "DL3043 ONBUILD FROM"
      [ "FROM alpine:3.19", "ONBUILD FROM ubuntu:22.04" ]
      [ "DL3043" ]
  , mkCase "DL3044 ENV self reference"
      [ "FROM alpine:3.19", "ENV FOO=bar BAZ=$FOO" ]
      [ "DL3044" ]
  , mkCase "DL3045 COPY relative without WORKDIR"
      [ "FROM alpine:3.19", "COPY app.py app.py" ]
      [ "DL3045" ]
  , mkCase "DL3046 useradd high uid without -l"
      [ "FROM debian:12", "RUN useradd -u 123456 appuser" ]
      [ "DL3046" ]
  , mkCase "DL3047 wget without progress"
      [ "FROM alpine:3.19", "RUN wget https://example.com/a.tar.gz" ]
      [ "DL3047" ]
  , mkCase "DL3048 invalid label key"
      [ "FROM alpine:3.19", "LABEL com.docker.bad=1" ]
      [ "DL3048" ]
  , mkCase "DL3059 consecutive RUNs"
      [ "FROM alpine:3.19", "RUN echo a", "RUN echo b" ]
      [ "DL3059" ]
  , mkCase "DL3059 chained RUNs ok"
      [ "FROM alpine:3.19", "RUN echo a && echo b", "RUN echo c" ]
      []
  , mkCase "DL3059 two single RUNs after chained"
      [ "FROM alpine:3.19", "RUN echo a && echo b", "RUN echo c", "RUN echo d" ]
      [ "DL3059" ]
  , mkCase "DL3060 yarn install without cache clean"
      [ "FROM node:20", "RUN yarn install" ]
      [ "DL3060" ]
  , mkCase "DL3061 instruction before FROM"
      [ "RUN echo early", "FROM alpine:3.19" ]
      [ "DL3061" ]
  , mkCase "DL3062 go install unpinned"
      [ "FROM golang:1.22", "RUN go install github.com/foo/bar" ]
      [ "DL3062" ]
  , mkCase "DL3063 reserved stage name"
      [ "FROM alpine:3.19 AS scratch" ]
      [ "DL3063" ]
  , mkCase "DL3064 sensitive ENV"
      [ "FROM alpine:3.19", "ENV DB_PASSWORD=secret" ]
      [ "DL3064" ]
  , mkCase "DL3065 redundant TARGETPLATFORM"
      [ "FROM --platform=$TARGETPLATFORM alpine:3.19" ]
      [ "DL3065" ]
  , mkCase "DL3067 COPY --from / /"
      [ "FROM alpine:3.19 AS src", "FROM alpine:3.19", "COPY --from=src / /" ]
      [ "DL3067" ]
  , mkCase "DL3068 pecl unpinned"
      [ "FROM php:8.3", "RUN pecl install redis" ]
      [ "DL3068" ]
  , mkCase "DL3069 composer unpinned"
      [ "FROM php:8.3", "RUN composer require monolog/monolog" ]
      [ "DL3069" ]
  , mkCase "DL3070 pie unpinned"
      [ "FROM php:8.3", "RUN pie install xdebug/xdebug" ]
      [ "DL3070" ]
  , mkCase "DL4000 MAINTAINER deprecated"
      [ "FROM alpine:3.19", "MAINTAINER dev@example.com" ]
      [ "DL4000" ]
  , mkCase "DL4001 wget and curl"
      [ "FROM alpine:3.19", "RUN curl -s https://example.com && wget -q https://example.com" ]
      [ "DL4001" ]
  , mkCase "DL4003 multiple CMD"
      [ "FROM alpine:3.19", "CMD [\"a\"]", "CMD [\"b\"]" ]
      [ "DL4003" ]
  , mkCase "DL4004 multiple ENTRYPOINT"
      [ "FROM alpine:3.19", "ENTRYPOINT [\"a\"]", "ENTRYPOINT [\"b\"]" ]
      [ "DL4004" ]
  , mkCase "DL4005 ln /bin/sh"
      [ "FROM alpine:3.19", "RUN ln -sf /bin/bash /bin/sh" ]
      [ "DL4005" ]
  , mkCase "DL4006 pipe without pipefail"
      [ "FROM alpine:3.19", "RUN echo hi | cat" ]
      [ "DL4006" ]
  , mkCase "DL4006 pipe with bash pipefail ok"
      [ "FROM debian:12", "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]", "RUN echo hi | cat" ]
      []
  , mkCase "DL4006 heredoc bash pipefail ok"
      [ "FROM debian:12", "RUN <<EOF bash", "set -euxo pipefail", "echo hi | cat", "EOF" ]
      []
  , mkCase "inline ignore pragma"
      [ "FROM alpine:3.19", "# hadolint ignore=DL3000", "WORKDIR rel" ]
      []
  , mkCase "stage ignore pragma"
      [ "# hadolint stage ignore=DL3011", "FROM alpine:3.19", "EXPOSE 70000", "FROM alpine:3.19", "EXPOSE 70000" ]
      [ "DL3011" ]
  , mkCase "global ignore pragma"
      [ "# hadolint global ignore=DL3006", "FROM ubuntu", "FROM debian" ]
      []
  , { name: "DL3026 allowed registries"
    , config: defaultConfig { allowedRegistries = Set.singleton "gcr.io" }
    , dockerfile: "FROM alpine:3.19\nFROM gcr.io/myproj/app:1.0\n"
    , expectCodes: [ "DL3026" ]
    }
  , { name: "DL3057 enabled via warningRules"
    , config: defaultConfig { warningRules = Set.singleton "DL3057" }
    , dockerfile: "FROM alpine:3.19\nRUN echo ok\n"
    , expectCodes: [ "DL3057" ]
    }
  ]

main :: Effect Unit
main = do
  Console.log ("Running " <> show (Array.length allTests) <> " unit tests (covering " <> show ruleCount <> " implemented DL rules)...")
  failures <- runAll allTests 0
  if failures == 0 then
    Console.log ("ALL " <> show (Array.length allTests) <> " UNIT TESTS PASSED!")
  else do
    Console.error (show failures <> " test(s) FAILED!")
    Process.exit' 1

runAll :: Array TestCase -> Int -> Effect Int
runAll tests failCount = case Array.uncons tests of
  Nothing -> pure failCount
  Just { head: tc, tail: rest } -> do
    ok <- runOne tc
    runAll rest (if ok then failCount else failCount + 1)

runOne :: TestCase -> Effect Boolean
runOne tc = case lintString tc.config tc.dockerfile of
  Left err -> do
    Console.error ("FAIL [" <> tc.name <> "]: parse error at line " <> show err.line <> ": " <> err.message)
    pure false
  Right checks -> do
    let got = Array.sort (map _.code checks)
    let want = Array.sort tc.expectCodes
    if got == want then pure true
    else do
      Console.error ("FAIL [" <> tc.name <> "]: expected " <> show want <> " got " <> show got)
      for_ checks (\c -> Console.error ("  line " <> show c.line <> " " <> c.code <> " " <> show c.severity <> ": " <> c.message))
      pure false
