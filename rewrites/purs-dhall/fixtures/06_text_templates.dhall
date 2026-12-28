-- Heavy text processing: Text/replace (empty & non-empty needles, dynamic replacement),
-- Text/show escaping, multiline indent stripping with `'''` and `''${` escapes.
let renderUpstream =
      \(name : Text) ->
      \(host : Text) ->
      \(port : Natural) ->
        let raw =
              ''
                upstream ${name} {
                    server ${host}:${Natural/show port};
                    # literal interpolation escape: ''${upstream_addr}
                    # literal double-single-quote: '''quoted'''
                }
              ''
        in  raw

let sanitize =
      \(s : Text) ->
        let s1 = Text/replace "" "IGNORED" s
        let s2 = Text/replace "  " " " s1
        let s3 = Text/replace "http://" "https://" s2
        in  Text/replace "TOKEN" "REDACTED" s3

let upstreams =
      [ renderUpstream "auth_pool" "10.0.1.10" 8001
      , renderUpstream "billing_pool" "10.0.1.20" 8002
      , renderUpstream "search_pool" "10.0.1.30" 8003
      , renderUpstream "notify_pool" "10.0.1.40" 8004
      ]

let fullConf =
      List/fold Text upstreams Text (\(u : Text) -> \(acc : Text) -> u ++ "\n" ++ acc) ""

let samplePayload = "url=http://api.example.com  auth=TOKEN  quote=\"hi\"  dollar=\$var\nline2\tend"

-- Partial application & symbolic replacement (tests HLamInfo quoting & vTextReplace)
let dynamicTemplate : Text -> Text =
      \(user : Text) -> Text/replace "{{USER}}" user "Hello {{USER}}, welcome back {{USER}}!"

in  { conf = fullConf
    , clean = sanitize samplePayload
    , escaped = Text/show samplePayload
    , dynamic = dynamicTemplate
    , emptyPartial = Text/replace ""
    , applied = dynamicTemplate "Ada"
    }
