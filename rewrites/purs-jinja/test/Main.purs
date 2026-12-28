module Test.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console as Console
import Jinja (JVal(..), compileEnv, mkDict, renderCompiled, renderString)
import Node.Process as Process

type SmokeCase =
  { name :: String
  , actual :: Either String String
  , expected :: String
  }

main :: Effect Unit
main = do
  let
    cases :: Array SmokeCase
    cases =
      [ { name: "basic var"
        , actual: renderString "Hello {{ name }}!" (mkDict [ Tuple "name" (JString "World") ])
        , expected: "Hello World!"
        }
      , { name: "autoescape"
        , actual: renderString "{{ x }}" (mkDict [ Tuple "x" (JString "<script>alert('a' & \"b\")</script>") ])
        , expected: "&lt;script&gt;alert(&#39;a&#39; &amp; &#34;b&#34;)&lt;/script&gt;"
        }
      , { name: "safe filter"
        , actual: renderString "{{ x | safe }}" (mkDict [ Tuple "x" (JString "<b>ok</b>") ])
        , expected: "<b>ok</b>"
        }
      , { name: "ws strip"
        , actual: renderString "  {{- 'hi' -}}  " (mkDict [])
        , expected: "hi"
        }
      , { name: "raw block"
        , actual: renderString "{% raw %}{{ x }} {% if %}{% endraw %}" (mkDict [])
        , expected: "{{ x }} {% if %}"
        }
      , { name: "if elif else"
        , actual: renderString "{% if n == 1 %}one{% elif n == 2 %}two{% else %}other{% endif %}" (mkDict [ Tuple "n" (JInt 2) ])
        , expected: "two"
        }
      , { name: "for loop + filter"
        , actual: renderString "{% for x in [1,2,3,4] if x is even %}{{ loop.index }}:{{ x }}({{ loop.first }},{{ loop.last }});{% endfor %}" (mkDict [])
        , expected: "1:2(True,False);2:4(False,True);"
        }
      , { name: "macro + call"
        , actual: renderString "{% macro box(t) %}<div title=\"{{ t }}\">{{ caller() }}</div>{% endmacro %}{% call box('hi') %}<span>{{ v }}</span>{% endcall %}" (mkDict [ Tuple "v" (JString "a&b") ])
        , expected: "<div title=\"hi\"><span>a&amp;b</span></div>"
        }
      , { name: "inheritance + super"
        , actual: do
            env <- compileEnv true (Map.fromFoldable
              [ Tuple "base.html" "<html><title>{% block title %}Base{% endblock %}</title>{% block body %}{% endblock %}</html>"
              , Tuple "child.html" "{% extends 'base.html' %}{% block title %}{{ super() }} - Child{% endblock %}{% block body %}<p>Hi</p>{% endblock %}"
              ])
            renderCompiled env "child.html" (mkDict [])
        , expected: "<html><title>Base - Child</title><p>Hi</p></html>"
        }
      ]
  let
    check acc c =
      case c.actual of
        Right out | out == c.expected -> pure (acc + 1)
        Right out -> do
          Console.error ("FAIL [" <> c.name <> "]:\n  expected: " <> show c.expected <> "\n  actual  : " <> show out)
          pure acc
        Left err -> do
          Console.error ("ERROR [" <> c.name <> "]: " <> err)
          pure acc
  passed <- foldM check 0 cases
  let total = Array.length cases
  Console.log ("purs-jinja unit smoke suite: " <> show passed <> " / " <> show total <> " passed")
  when (passed /= total) (Process.exit' 1)
  where
  foldM :: forall a b. (b -> a -> Effect b) -> b -> Array a -> Effect b
  foldM f init xs = go init 0
    where
    go acc i = case Array.index xs i of
      Just x -> do
        acc' <- f acc x
        go acc' (i + 1)
      Nothing -> pure acc
