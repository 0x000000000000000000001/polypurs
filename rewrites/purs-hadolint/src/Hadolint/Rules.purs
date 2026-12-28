module Hadolint.Rules
  ( Config
  , defaultConfig
  , allRules
  , analyze
  , ruleCount
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Hadolint.Ast (Dockerfile, Instruction(..), InstructionPos, LineNumber)
import Hadolint.Pragma (parseGlobalIgnorePragma, parseIgnorePragma, parseStageIgnorePragma)
import Hadolint.Rule (CheckFailure, DLSeverity(..), Rule, runRules)
import Hadolint.Rules.Docker as D
import Hadolint.Rules.PackageManagers as PM
import Hadolint.Rules.Shell as S
import Hadolint.Shell (ParsedShell)

type Config =
  { ignoreRules :: Set.Set String
  , allowedRegistries :: Set.Set String
  , disableIgnorePragma :: Boolean
  , errorRules :: Set.Set String
  , warningRules :: Set.Set String
  , infoRules :: Set.Set String
  , styleRules :: Set.Set String
  }

defaultConfig :: Config
defaultConfig =
  { ignoreRules: Set.empty
  , allowedRegistries: Set.empty
  , disableIgnorePragma: false
  , errorRules: Set.empty
  , warningRules: Set.empty
  , infoRules: Set.empty
  , styleRules: Set.empty
  }

ruleCount :: Int
ruleCount = 65

allRules :: Config -> Array (Rule ParsedShell)
allRules cfg =
  [ D.dl1001
  , D.dl3000
  , S.dl3001
  , D.dl3002
  , S.dl3003
  , S.dl3004
  , D.dl3006
  , D.dl3007
  , PM.dl3008
  , PM.dl3009
  , D.dl3010
  , D.dl3011
  , D.dl3012
  , PM.dl3013
  , PM.dl3014
  , PM.dl3015
  , PM.dl3016
  , PM.dl3018
  , PM.dl3019
  , D.dl3020
  , D.dl3021
  , D.dl3022
  , D.dl3023
  , D.dl3024
  , D.dl3025
  , D.dl3026 cfg.allowedRegistries
  , S.dl3027
  , PM.dl3028
  , D.dl3029
  , PM.dl3030
  , PM.dl3032
  , PM.dl3033
  , PM.dl3034
  , PM.dl3035
  , PM.dl3036
  , PM.dl3037
  , PM.dl3038
  , PM.dl3040
  , PM.dl3041
  , PM.dl3042
  , D.dl3043
  , D.dl3044
  , D.dl3045
  , S.dl3046
  , S.dl3047
  , D.dl3048
  , D.dl3057
  , S.dl3059
  , PM.dl3060
  , D.dl3061
  , PM.dl3062
  , D.dl3063
  , D.dl3064
  , D.dl3065
  , D.dl3066
  , D.dl3067
  , PM.dl3068
  , PM.dl3069
  , PM.dl3070
  , D.dl4000
  , S.dl4001
  , D.dl4003
  , D.dl4004
  , S.dl4005
  , S.dl4006
  ]

type PragmaState =
  { ignored :: Map.Map LineNumber (Set.Set String)
  , stageIgnored :: Map.Map LineNumber (Set.Set String)
  , globalIgnored :: Set.Set String
  }

collectPragmas :: forall a. Dockerfile a -> PragmaState
collectPragmas = foldl step { ignored: Map.empty, stageIgnored: Map.empty, globalIgnored: Set.empty }
  where
  step :: PragmaState -> InstructionPos a -> PragmaState
  step acc pos = case pos.instruction of
    Comment com ->
      let
        acc1 = case parseIgnorePragma com of
          Just rules | not (Array.null rules) ->
            acc { ignored = Map.insert (pos.lineNumber + 1) (Set.fromFoldable rules) acc.ignored }
          _ -> acc
        acc2 = case parseStageIgnorePragma com of
          Just rules | not (Array.null rules) ->
            acc1 { stageIgnored = Map.insert (pos.lineNumber + 1) (Set.fromFoldable rules) acc1.stageIgnored }
          _ -> acc1
      in
        case parseGlobalIgnorePragma com of
          Just rules | not (Array.null rules) ->
            acc2 { globalIgnored = Set.union (Set.fromFoldable rules) acc2.globalIgnored }
          _ -> acc2
    From _ ->
      if Map.member pos.lineNumber acc.stageIgnored then acc
      else acc { stageIgnored = Map.insert pos.lineNumber Set.empty acc.stageIgnored }
    _ -> acc

analyze :: Config -> Dockerfile ParsedShell -> Array CheckFailure
analyze cfg instrs =
  let
    pragmas = collectPragmas instrs
    rawFailures = runRules (allRules cfg) instrs
    filteredByPragma =
      if cfg.disableIgnorePragma then rawFailures
      else Array.filter (not <<< isIgnoredByPragma pragmas) rawFailures
    withSeverity = map (applySeverityOverrides cfg) filteredByPragma
    finalFailures = Array.filter (\f -> not (Set.member f.code cfg.ignoreRules) && f.severity /= DLIgnoreC) withSeverity
  in
    Array.sortBy (\a b -> compare a.line b.line <> compare a.code b.code) finalFailures

isIgnoredByPragma :: PragmaState -> CheckFailure -> Boolean
isIgnoredByPragma pragmas f =
  Set.member f.code pragmas.globalIgnored
    || (case Map.lookup f.line pragmas.ignored of
          Just s -> Set.member f.code s
          Nothing -> false)
    || (case Map.lookupLT f.line pragmas.stageIgnored of
          Just { value: s } -> Set.member f.code s
          Nothing -> false)

applySeverityOverrides :: Config -> CheckFailure -> CheckFailure
applySeverityOverrides cfg f =
  let
    s1 = if Set.member f.code cfg.styleRules then DLStyleC else f.severity
    s2 = if Set.member f.code cfg.infoRules then DLInfoC else s1
    s3 = if Set.member f.code cfg.warningRules then DLWarningC else s2
    s4 = if Set.member f.code cfg.errorRules then DLErrorC else s3
  in
    f { severity = s4 }
