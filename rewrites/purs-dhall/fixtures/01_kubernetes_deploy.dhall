-- Realistic Kubernetes service manifest generator exercising schemas,
-- record completion `::`, recursive merge `/\`, overrides `//`, type merge `//\\`,
-- `Optional` + `merge`, `List/build`, `List/fold`, `List/indexed`, and multiline templates.
let EnvVar = { name : Text, value : Text }

let ResourceSpec =
      { Type = { cpuMillis : Natural, memMi : Natural }
      , default = { cpuMillis = 250, memMi = 256 }
      }

let Probe = < Http : { path : Text, port : Natural } | Exec : List Text | Disabled >

let ContainerSchema =
      { Type =
          { name : Text
          , image : Text
          , port : Natural
          , env : List EnvVar
          , resources : ResourceSpec.Type
          , probe : Probe
          , tag : Optional Text
          }
      , default =
          { port = 8080
          , env = [] : List EnvVar
          , resources = ResourceSpec::{=}
          , probe = Probe.Disabled
          , tag = None Text
          }
      }

let renderProbe =
      \(p : Probe) ->
        merge
          { Http = \(h : { path : Text, port : Natural }) ->
              "http://localhost:${Natural/show h.port}${h.path}"
          , Exec = \(cmd : List Text) ->
              List/fold Text cmd Text (\(x : Text) -> \(acc : Text) -> "${x} ${acc}") "exec"
          , Disabled = "none"
          }
          p

let renderTag =
      \(t : Optional Text) ->
        merge { Some = \(v : Text) -> ":${v}", None = ":latest" } t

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

let baseLabels = { app = "payments", tier = "backend", managed = True }

let prodOverrides = { tier = "critical", replicas = 4 }

let mergedMeta =
      { meta.labels = baseLabels // prodOverrides, meta.region = "eu-west-1" }
        /\ { meta.zone = "a", audit = { enabled = True, retentionDays = 90 } }

let ExtraFields = { region : Text }

let CombinedConfigType = { name : Text, replicas : Natural } //\\ ExtraFields

let services : List ContainerSchema.Type =
      [ ContainerSchema::{
        , name = "api-gateway"
        , image = "ghcr.io/acme/gateway"
        , port = 8443
        , env = [ { name = "LOG_LEVEL", value = "info" }, { name = "WORKERS", value = "8" } ]
        , resources = ResourceSpec::{ cpuMillis = 1000, memMi = 1024 }
        , probe = Probe.Http { path = "/healthz", port = 8443 }
        , tag = Some "v2.4.1"
        }
      , ContainerSchema::{
        , name = "ledger-worker"
        , image = "ghcr.io/acme/ledger"
        , env = [ { name = "QUEUE", value = "tx-v2" } ]
        , probe = Probe.Exec [ "/bin/check", "--ready" ]
        , tag = Some "v2.4.0"
        }
      , ContainerSchema::{
        , name = "metrics-sidecar"
        , image = "ghcr.io/acme/metrics"
        , port = 9090
        }
      ]

let rendered =
      map
        { index : Natural, value : ContainerSchema.Type }
        { idx : Natural
        , fullImage : Text
        , probeDesc : Text
        , totalScore : Natural
        , startupScript : Text
        }
        ( \(entry : { index : Natural, value : ContainerSchema.Type }) ->
            let c = entry.value
            let img = "${c.image}${renderTag c.tag}"
            let script =
                  ''
                    #!/bin/sh
                    set -eu
                    echo "starting ${c.name} on ${Natural/show c.port}"
                  ''
            in  { idx = entry.index
                , fullImage = img
                , probeDesc = renderProbe c.probe
                , totalScore = c.resources.cpuMillis + c.resources.memMi * 2 + List/length EnvVar c.env
                , startupScript = script
                }
        )
        (List/indexed ContainerSchema.Type services)

let summary : CombinedConfigType =
      { name = "payments-stack", replicas = mergedMeta.meta.labels.replicas, region = mergedMeta.meta.region }

in  { summary = summary
    , meta = mergedMeta
    , containers = rendered
    , count = List/length ContainerSchema.Type services
    }
