module Hadolint.Rules.Docker
  ( dl1001
  , dl3000
  , dl3002
  , dl3006
  , dl3007
  , dl3010
  , dl3011
  , dl3012
  , dl3020
  , dl3021
  , dl3022
  , dl3023
  , dl3024
  , dl3025
  , dl3026
  , dl3029
  , dl3043
  , dl3044
  , dl3045
  , dl3048
  , dl3057
  , dl3061
  , dl3063
  , dl3064
  , dl3065
  , dl3066
  , dl3067
  , dl4000
  , dl4003
  , dl4004
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, elem, foldl)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..), fst)
import Hadolint.Ast
  ( Arguments(..)
  , BaseImage(..)
  , CheckArgs(..)
  , CopyFlags(..)
  , Healthcheck(..)
  , Image(..)
  , Instruction(..)
  , LineNumber
  , PortSpec(..)
  , RunFlags(..)
  , RunMount(..)
  , parseImageRef
  )
import Hadolint.Pragma (parseIgnorePragma)
import Hadolint.Rule
  ( DLSeverity(..)
  , Rule
  , aliasMustBe
  , archiveFileFormatExtensions
  , customRule
  , dropQuotes
  , endsWith
  , foldArguments
  , isAsciiAlpha
  , isAsciiAlphaNum
  , isAsciiDigit
  , isAsciiLower
  , isWindowsAbsolute
  , onbuild
  , simpleRule
  , startsWith
  , veryCustomRule
  )
import Hadolint.Shell (Command, ParsedShell)
import Hadolint.Shell as Shell

-- DL1001: Please refrain from using inline ignore pragmas (DLIgnoreC by default)
dl1001 :: Rule ParsedShell
dl1001 = simpleRule "DL1001" DLIgnoreC
  "Please refrain from using inline ignore pragmas `# hadolint ignore=DLxxxx`."
  check
  where
  check = case _ of
    Comment com -> case parseIgnorePragma com of
      Just _ -> false
      Nothing -> true
    _ -> true

-- DL3000: Use absolute WORKDIR
dl3000 :: forall a. Rule a
dl3000 = simpleRule "DL3000" DLErrorC "Use absolute WORKDIR" check
  where
  check = case _ of
    Workdir loc ->
      let q = dropQuotes loc
      in startsWith "$" q || startsWith "/" q || isWindowsAbsolute q
    _ -> true

-- DL3002: Last USER should not be root
type Dl3002Env = Map.Map String String

data Dl3002Acc
  = Dl3002Empty
  | Dl3002Acc
      { stageLine :: LineNumber
      , users :: Map.Map LineNumber LineNumber
      , stageEnv :: Dl3002Env
      , stageAlias :: Maybe String
      , stageEnvs :: Map.Map String Dl3002Env
      }

dl3002 :: forall a. Rule a
dl3002 = veryCustomRule step Dl3002Empty markFailures
  where
  code = "DL3002"
  severity = DLWarningC
  message = "Last USER should not be root"

  step line st = case _ of
    From bi -> st { state = rememberStage line bi st.state }
    User user ->
      let expanded = expandVars (envOf st.state) (dropQuotes user)
      in if isRoot expanded then st { state = rememberLine line st.state }
         else st { state = forgetStage st.state }
    Env pairs -> st { state = registerEnvs pairs st.state }
    _ -> st

  isRoot u =
    startsWith "root:" u || startsWith "0:" u || u == "root" || u == "0"

  markFailures st = case st.state of
    Dl3002Empty -> st.failures
    Dl3002Acc { users } ->
      st.failures <> map (\l -> { code, severity, message, line: l }) (Array.fromFoldable (Map.values users))

  rememberStage line (BaseImage bi) = case _ of
    Dl3002Empty ->
      Dl3002Acc
        { stageLine: line
        , users: Map.empty
        , stageEnv: Map.empty
        , stageAlias: bi.alias
        , stageEnvs: Map.empty
        }
    Dl3002Acc acc ->
      let
        saved = case acc.stageAlias of
          Just name -> Map.insert (String.toLower name) acc.stageEnv acc.stageEnvs
          Nothing -> acc.stageEnvs
        Image img = bi.image
        inherited = case img.registryName, bi.tag, bi.digest of
          Nothing, Nothing, Nothing -> fromMaybe Map.empty (Map.lookup img.imageName saved)
          _, _, _ -> Map.empty
      in
        Dl3002Acc
          { stageLine: line
          , users: acc.users
          , stageEnv: inherited
          , stageAlias: bi.alias
          , stageEnvs: saved
          }

  forgetStage = case _ of
    Dl3002Empty -> Dl3002Empty
    Dl3002Acc acc -> Dl3002Acc (acc { users = Map.delete acc.stageLine acc.users })

  rememberLine line = case _ of
    Dl3002Empty -> Dl3002Empty
    Dl3002Acc acc -> Dl3002Acc (acc { users = Map.insert acc.stageLine line acc.users })

  registerEnvs pairs = case _ of
    Dl3002Empty -> Dl3002Empty
    Dl3002Acc acc ->
      let
        env' = foldl (\m (Tuple k v) -> Map.insert k (expandVars m (dropQuotes v)) m) acc.stageEnv pairs
      in
        Dl3002Acc (acc { stageEnv = env' })

  envOf = case _ of
    Dl3002Empty -> Map.empty
    Dl3002Acc acc -> acc.stageEnv

expandVars :: Dl3002Env -> String -> String
expandVars env = go
  where
  go text
    | CU.length text == 0 = text
    | otherwise =
        case String.indexOf (String.Pattern "$") text of
          Nothing -> text
          Just idx ->
            let
              before = CU.take idx text
              afterDollar = CU.drop (idx + 1) text
              res = takeVar afterDollar
            in
              before <> res.rep <> go res.after

  takeVar rest
    | startsWith "$" rest = { rep: "$", after: CU.drop 1 rest }
    | startsWith "{" rest =
        let inner = CU.drop 1 rest
        in case String.indexOf (String.Pattern "}") inner of
          Just closeIdx ->
            let
              name = CU.take closeIdx inner
              after = CU.drop (closeIdx + 1) inner
            in
              if validVarName name then
                case Map.lookup name env of
                  Just val -> { rep: val, after }
                  Nothing -> { rep: "$", after: rest }
              else
                { rep: "$", after: rest }
          Nothing -> { rep: "$", after: rest }
    | otherwise =
        let
          cs = CU.toCharArray rest
          nLen = Array.length (Array.takeWhile isVarChar cs)
          name = CU.take nLen rest
          after = CU.drop nLen rest
        in
          if validVarName name then
            case Map.lookup name env of
              Just val -> { rep: val, after }
              Nothing -> { rep: "$" <> name, after }
          else
            { rep: "$", after: rest }

  validVarName name = case CU.charAt 0 name of
    Just c -> isVarStart c && Array.all isVarChar (CU.toCharArray name)
    Nothing -> false

  isVarStart c = c == '_' || isAsciiAlpha c
  isVarChar c = c == '_' || isAsciiAlphaNum c

-- DL3006: Always tag the version of an image explicitly
dl3006 :: forall a. Rule a
dl3006 = customRule step Set.empty
  where
  code = "DL3006"
  severity = DLWarningC
  message = "Always tag the version of an image explicitly"

  step line st = case _ of
    From (BaseImage bi) ->
      let
        newSet = case bi.alias of
          Just als -> Set.insert als st.state
          Nothing -> st.state
        st' = st { state = newSet }
        Image img = bi.image
      in
        if img.imageName == "scratch" || isJust bi.digest then
          st'
        else case bi.tag of
          Nothing ->
            if isPreviousStage (dropQuotes img.imageName) st.state then st'
            else st' { failures = Array.snoc st'.failures { code, severity, message, line } }
          Just _ -> st'
    _ -> st

  isPreviousStage imgName aliases
    | startsWith "$" imgName = true
    | String.contains (String.Pattern "$") imgName =
        any (matchesLiterals (literalParts imgName)) (Array.fromFoldable aliases)
    | otherwise = Set.member imgName aliases

  literalParts t =
    case String.indexOf (String.Pattern "$") t of
      Nothing -> [ t ]
      Just idx ->
        let
          lit = CU.take idx t
          rest = CU.drop (idx + 1) t
          afterVar = dropVariable rest
        in
          Array.cons lit (literalParts afterVar)

  dropVariable r
    | startsWith "{" r =
        case String.indexOf (String.Pattern "}") r of
          Just idx -> CU.drop (idx + 1) r
          Nothing -> ""
    | otherwise =
        let cs = CU.toCharArray r
            nLen = Array.length (Array.takeWhile (\c -> isAsciiAlphaNum c || c == '_') cs)
        in CU.drop nLen r

  matchesLiterals parts t = case Array.uncons parts of
    Nothing -> CU.length t == 0
    Just { head: first, tail: rest } ->
      if startsWith first t then goMatch rest (CU.drop (CU.length first) t)
      else false

  goMatch lits r = case Array.uncons lits of
    Nothing -> CU.length r == 0
    Just { head: lit, tail: more } ->
      if Array.null more then endsWith lit r
      else case String.indexOf (String.Pattern lit) r of
        Nothing -> false
        Just idx -> goMatch more (CU.drop (idx + CU.length lit) r)

-- DL3007: Using latest is prone to errors
dl3007 :: forall a. Rule a
dl3007 = simpleRule "DL3007" DLWarningC
  "Using latest is prone to errors if the image will ever update. Pin the version explicitly to a release tag"
  check
  where
  check = case _ of
    From (BaseImage { tag: Just _, digest: Just _ }) -> true
    From (BaseImage { tag: Just t }) -> t /= "latest"
    _ -> true

-- DL3010: Use `ADD` for extracting archives into an image
type Dl3010Acc =
  { archives :: Set.Set (Tuple LineNumber String)
  , extracted :: Set.Set (Tuple LineNumber String)
  }

dl3010 :: Rule ParsedShell
dl3010 = veryCustomRule step { archives: Set.empty, extracted: Set.empty } markFailures
  where
  code = "DL3010"
  severity = DLInfoC
  message = "Use `ADD` for extracting archives into an image"

  step line st = case _ of
    From _ -> { failures: st.failures, state: { archives: Set.empty, extracted: Set.empty } }
    Copy { sources, target } (CopyFlags { from: Nothing }) ->
      let
        newArch =
          if isArchive target then
            Set.insert (Tuple line (basename target)) st.state.archives
          else
            foldl
              ( \acc s ->
                  if isArchive s then Set.insert (Tuple line (basename s)) acc else acc
              )
              st.state.archives
              sources
      in
        st { state = st.state { archives = newArch } }
    Run args _ ->
      let
        ex = foldArguments (getExtractedArchives st.state.archives) args
      in
        st { state = st.state { extracted = Set.union ex st.state.extracted } }
    _ -> st

  markFailures st =
    st.failures <> map (\(Tuple l _) -> { code, severity, message, line: l }) (Array.fromFoldable st.state.extracted)

  getExtractedArchives archives ps =
    Set.filter (\a -> any (extractsThisArchive a) ps.presentCommands) archives

  extractsThisArchive (Tuple _ archive) cmd =
    (isTarExtract cmd || isUnzipCmd cmd) && elem archive (map basename (Shell.getArgsNoFlags cmd))

  isTarExtract :: Command -> Boolean
  isTarExtract cmd =
    cmd.name == "tar" && (any longExtract args || any shortExtract args)
    where
    args = Shell.getArgs cmd
    longExtract f = f == "--extract" || f == "--get"
    shortExtract f = startsWith "-" f && String.contains (String.Pattern "x") f

  isUnzipCmd :: Command -> Boolean
  isUnzipCmd cmd =
    elem cmd.name [ "unzip", "gunzip", "bunzip2", "unlzma", "unxz", "zgz", "uncompress", "zcat", "gzcat" ]

  basename s =
    let
      q = dropQuotes s
      cs = CU.toCharArray q
      rev = Array.reverse cs
      taken = Array.takeWhile (\c -> c /= '/' && c /= '\\') rev
    in
      CU.fromCharArray (Array.reverse taken)

  isArchive s =
    let q = dropQuotes s
    in any (\ext -> endsWith ext q) archiveFileFormatExtensions

-- DL3011: Valid UNIX ports range from 0 to 65535
dl3011 :: forall a. Rule a
dl3011 = simpleRule "DL3011" DLErrorC "Valid UNIX ports range from 0 to 65535" check
  where
  check = case _ of
    Expose ports -> Array.all validPort ports
    _ -> true
  validPort = case _ of
    PortSingle p _ -> p >= 0 && p <= 65535
    PortRange lo hi _ -> lo >= 0 && lo <= 65535 && hi >= 0 && hi <= 65535
    PortVar _ -> true

-- DL3012: Multiple `HEALTHCHECK` instructions
dl3012 :: forall a. Rule a
dl3012 = customRule step false
  where
  code = "DL3012"
  severity = DLErrorC
  message = "Multiple `HEALTHCHECK` instructions"

  step line st = case _ of
    From _ -> st { state = false }
    Healthcheck _ ->
      if not st.state then st { state = true }
      else st { failures = Array.snoc st.failures { code, severity, message, line } }
    _ -> st

-- DL3020: Use COPY instead of ADD for files and folders
dl3020 :: forall a. Rule a
dl3020 = simpleRule "DL3020" DLErrorC "Use COPY instead of ADD for files and folders" check
  where
  check = case _ of
    Add { sources } _ -> Array.all (\s -> isArchive s || isUrl s) sources
    _ -> true
  isArchive s =
    let q = dropQuotes s
    in any (\ext -> endsWith ext q) archiveFileFormatExtensions
  isUrl s =
    let q = dropQuotes s
    in startsWith "https://" q || startsWith "http://" q

-- DL3021: COPY with more than 2 arguments requires the last argument to end with /
dl3021 :: forall a. Rule a
dl3021 = simpleRule "DL3021" DLErrorC
  "COPY with more than 2 arguments requires the last argument to end with /"
  check
  where
  check = case _ of
    Copy { sources, target } _ | Array.length sources > 1 ->
      let q = dropQuotes target
      in CU.length q > 0 && endsWith "/" q
    _ -> true

-- DL3022: `COPY --from` should reference a previously defined `FROM` alias
type Dl3022Acc = { count :: Int, names :: Set.Set String }

dl3022 :: forall a. Rule a
dl3022 = customRule step { count: 0, names: Set.empty }
  where
  code = "DL3022"
  severity = DLWarningC
  message = "`COPY --from` should reference a previously defined `FROM` alias"

  step line st = case _ of
    From (BaseImage { alias: Just als }) ->
      st { state = { count: st.state.count + 1, names: Set.insert als st.state.names } }
    From (BaseImage { alias: Nothing }) ->
      st { state = st.state { count = st.state.count + 1 } }
    Copy _ (CopyFlags { from: Just src }) ->
      if String.contains (String.Pattern ":") (dropQuotes src)
        || String.contains (String.Pattern "$") src
        || Set.member src st.state.names
      then st
      else case Int.fromString src of
        Just v | v >= 0 && v < st.state.count -> st
        _ -> st { failures = Array.snoc st.failures { code, severity, message, line } }
    _ -> st

-- DL3023: `COPY --from` cannot reference its own `FROM` alias
dl3023 :: forall a. Rule a
dl3023 = customRule step (Nothing :: Maybe (Instruction a))
  where
  code = "DL3023"
  severity = DLErrorC
  message = "`COPY --from` cannot reference its own `FROM` alias"

  step line st instr = case instr of
    From _ -> st { state = Just instr }
    Copy _ (CopyFlags { from: Just stageName }) ->
      case st.state of
        Just fromInstr ->
          if aliasMustBe (_ /= stageName) fromInstr then st
          else st { failures = Array.snoc st.failures { code, severity, message, line } }
        Nothing -> st
    _ -> st

-- DL3024: FROM aliases (stage names) must be unique
dl3024 :: forall a. Rule a
dl3024 = customRule step Set.empty
  where
  code = "DL3024"
  severity = DLErrorC
  message = "FROM aliases (stage names) must be unique"

  step line st = case _ of
    From (BaseImage { alias: Just als }) ->
      if Set.member als st.state then
        st { failures = Array.snoc st.failures { code, severity, message, line } }
      else
        st { state = Set.insert als st.state }
    _ -> st

-- DL3025: Use arguments JSON notation for CMD and ENTRYPOINT arguments
dl3025 :: forall a. Rule a
dl3025 = simpleRule "DL3025" DLWarningC
  "Use arguments JSON notation for CMD and ENTRYPOINT arguments"
  check
  where
  check = case _ of
    Cmd (ArgumentsText _) -> false
    Entrypoint (ArgumentsText _) -> false
    Healthcheck (Check (CheckArgs { checkCommand: ArgumentsText _ })) -> false
    _ -> true

-- DL3026: Use only an allowed registry
dl3026 :: forall a. Set.Set String -> Rule a
dl3026 allowed
  | Set.isEmpty allowed = const []
  | otherwise = customRule step Set.empty
      where
      code = "DL3026"
      severity = DLErrorC
      message =
        "Use only an allowed registry ("
          <> String.joinWith ", " (Array.fromFoldable allowed)
          <> ") in the FROM image"

      step line st = case _ of
        From (BaseImage { image, alias }) ->
          let
            st' = case alias of
              Just als -> st { state = Set.insert als st.state }
              Nothing -> st
          in
            if doCheck st.state image then st'
            else st' { failures = Array.snoc st'.failures { code, severity, message, line } }
        Copy _ (CopyFlags { from: Just src }) ->
          let ref = parseImageRef src
          in if doCheck st.state ref.image then st
             else st { failures = Array.snoc st.failures { code, severity, message, line } }
        Run _ (RunFlags { mounts }) ->
          if Array.all (checkMount st.state) mounts then st
          else st { failures = Array.snoc st.failures { code, severity, message, line } }
        _ -> st

      checkMount aliases = case _ of
        CacheMount { from: mFrom } ->
          let ref = parseImageRef (fromMaybe "scratch" mFrom)
          in doCheck aliases ref.image
        BindMount { from: mFrom } ->
          let ref = parseImageRef (fromMaybe "scratch" mFrom)
          in doCheck aliases ref.image
        _ -> true

      doCheck aliases (Image { registryName, imageName }) =
        Set.member imageName aliases
          || case registryName of
               Just r -> isRegistryAllowed r
               Nothing ->
                 imageName == "scratch"
                   || isRegistryAllowed "docker.io"
                   || isRegistryAllowed "hub.docker.com"

      isRegistryAllowed reg = any (\pat -> matchRegistry pat reg) (Array.fromFoldable allowed)

      matchRegistry pat reg
        | pat == "*" = true
        | startsWith "*" pat = endsWith (CU.drop 1 pat) reg
        | endsWith "*" pat = startsWith (CU.take (CU.length pat - 1) pat) reg
        | otherwise = reg == pat

-- DL3029: Do not use --platform flag with FROM
dl3029 :: forall a. Rule a
dl3029 = simpleRule "DL3029" DLWarningC "Do not use --platform flag with FROM" check
  where
  check = case _ of
    From (BaseImage { platform: Just p }) ->
      String.contains (String.Pattern "BUILDPLATFORM") p
        || String.contains (String.Pattern "TARGETPLATFORM") p
    _ -> true

-- DL3043: `ONBUILD`, `FROM` or `MAINTAINER` triggered from within `ONBUILD` instruction.
dl3043 :: forall a. Rule a
dl3043 = simpleRule "DL3043" DLErrorC
  "`ONBUILD`, `FROM` or `MAINTAINER` triggered from within `ONBUILD` instruction."
  check
  where
  check = case _ of
    OnBuild (OnBuild _) -> false
    OnBuild (From _) -> false
    OnBuild (Maintainer _) -> false
    _ -> true

-- DL3044: Do not refer to an environment variable within the same `ENV` statement where it is defined.
dl3044 :: forall a. Rule a
dl3044 = customRule step Set.empty
  where
  code = "DL3044"
  severity = DLErrorC
  message = "Do not refer to an environment variable within the same `ENV` statement where it is defined."

  step line st = case _ of
    Env pairs ->
      let
        newState = foldl (\acc (Tuple k _) -> Set.insert k acc) st.state pairs
        refs = listOfReferences pairs
        bad = Array.any (\v -> not (Set.member v st.state)) refs
        st' = st { state = newState }
      in
        if bad then st' { failures = Array.snoc st'.failures { code, severity, message, line } }
        else st'
    Arg arg _ -> st { state = Set.insert arg st.state }
    _ -> st

  listOfReferences pairs =
    let
      indexed = Array.mapWithIndex (\i p -> Tuple i p) pairs
    in
      Array.mapMaybe
        ( \(Tuple idx (Tuple var _)) ->
            let
              otherVals = map (\(Tuple _ (Tuple _ v)) -> withoutEscapedDollars v) (Array.filter (\(Tuple j _) -> j /= idx) indexed)
            in
              if isRefInAny var otherVals then Just var else Nothing
        )
        indexed

  withoutEscapedDollars s =
    let
      cs = CU.toCharArray s
      len = Array.length cs
    in
      CU.fromCharArray (go cs len 0 [])
    where
    go cs len i acc
      | i >= len = acc
      | otherwise = case Array.index cs i of
          Just '\\' ->
            case Array.index cs (i + 1) of
              Just '$' -> go cs len (i + 2) acc
              Just c -> go cs len (i + 2) (Array.snoc (Array.snoc acc '\\') c)
              Nothing -> Array.snoc acc '\\'
          Just c -> go cs len (i + 1) (Array.snoc acc c)
          Nothing -> acc

  isRefInAny var vals =
    any
      ( \v ->
          String.contains (String.Pattern ("${" <> var <> "}")) v
            || bareVariableInText var v
      )
      vals

  bareVariableInText v t =
    let
      pat = "$" <> v
    in
      if not (String.contains (String.Pattern pat) t) then false
      else
        let parts = Array.drop 1 (String.split (String.Pattern pat) t)
        in any terminatesVarName parts

  terminatesVarName x = case CU.charAt 0 x of
    Nothing -> true
    Just c -> not (c == '_' || isAsciiAlphaNum c)

-- DL3045: `COPY` to a relative destination without `WORKDIR` set.
data Dl3045Stage = Dl3045Named String | Dl3045None

derive instance eqDl3045Stage :: Eq Dl3045Stage
derive instance ordDl3045Stage :: Ord Dl3045Stage

data Dl3045Acc
  = Dl3045Empty
  | Dl3045Acc { current :: Dl3045Stage, workdirSet :: Map.Map Dl3045Stage Boolean }

dl3045 :: forall a. Rule a
dl3045 = customRule step Dl3045Empty
  where
  code = "DL3045"
  severity = DLWarningC
  message = "`COPY` to a relative destination without `WORKDIR` set."

  step line st = case _ of
    From bi -> st { state = rememberStage bi st.state }
    Workdir _ -> st { state = rememberWorkdir st.state }
    Copy { target } _ ->
      let
        q = dropQuotes target
        hasWorkdir = case st.state of
          Dl3045Acc acc -> fromMaybe false (Map.lookup acc.current acc.workdirSet)
          Dl3045Empty -> false
      in
        if hasWorkdir || startsWith "/" q || isWindowsAbsolute q || startsWith "$" q then
          st
        else
          st { failures = Array.snoc st.failures { code, severity, message, line } }
    _ -> st

  rememberStage (BaseImage { alias, image: Image { imageName } }) = case _ of
    Dl3045Empty ->
      let cur = Dl3045Named (fromMaybe imageName alias)
      in Dl3045Acc { current: cur, workdirSet: Map.empty }
    Dl3045Acc acc ->
      let
        cur = Dl3045Named (fromMaybe imageName alias)
        parentVal = fromMaybe false (Map.lookup (Dl3045Named imageName) acc.workdirSet)
      in
        Dl3045Acc { current: cur, workdirSet: Map.insert cur parentVal acc.workdirSet }

  rememberWorkdir = case _ of
    Dl3045Empty -> Dl3045Acc { current: Dl3045None, workdirSet: Map.singleton Dl3045None true }
    Dl3045Acc acc -> Dl3045Acc (acc { workdirSet = Map.insert acc.current true acc.workdirSet })

-- DL3048: Invalid label key.
dl3048 :: forall a. Rule a
dl3048 = simpleRule "DL3048" DLStyleC "Invalid label key." check
  where
  check = case _ of
    Label pairs -> Array.all (isValidKey <<< fst) pairs
    _ -> true

  isValidKey k =
    let
      len = CU.length k
    in
      len > 0
        && (case CU.charAt 0 k of
              Just c -> isAsciiLower c
              Nothing -> false)
        && (case CU.charAt (len - 1) k of
              Just c -> isAsciiLower c || isAsciiDigit c
              Nothing -> false)
        && Array.all isValidChar (CU.toCharArray k)
        && not (hasReservedNamespace k)
        && not (String.contains (String.Pattern "..") k || String.contains (String.Pattern "--") k)

  isValidChar c = isAsciiLower c || isAsciiDigit c || c == '.' || c == '-' || c == '_' || c == '/'

  hasReservedNamespace l =
    startsWith "com.docker." l
      || startsWith "io.docker." l
      || startsWith "org.dockerproject." l

-- DL3057: `HEALTHCHECK` instruction missing. (DLIgnoreC by default)
newtype StageId = StageId { src :: String, name :: String, line :: LineNumber }

derive instance eqStageId :: Eq StageId
derive instance ordStageId :: Ord StageId

data Dl3057Acc
  = Dl3057Empty
  | Dl3057Acc StageId (Set.Set StageId) (Set.Set StageId)

dl3057 :: forall a. Rule a
dl3057 = veryCustomRule step Dl3057Empty markFailures
  where
  code = "DL3057"
  severity = DLIgnoreC
  message = "`HEALTHCHECK` instruction missing."

  step line st = case _ of
    From (BaseImage { image: Image { imageName }, alias }) ->
      let
        sid = StageId { src: imageName, name: fromMaybe imageName alias, line }
      in
        st { state = enterStage imageName sid st.state }
    Healthcheck _ -> st { state = markGood st.state }
    _ -> st

  enterStage src sid = case _ of
    Dl3057Empty -> Dl3057Acc sid Set.empty (Set.singleton sid)
    Dl3057Acc _ g b ->
      if not (Set.isEmpty (Set.filter (\(StageId s) -> s.name == src) g)) then
        Dl3057Acc sid (Set.insert sid g) b
      else
        Dl3057Acc sid g (Set.insert sid b)

  markGood = case _ of
    Dl3057Empty -> Dl3057Empty
    Dl3057Acc sid g b ->
      let
        nowGood = recurseGood b sid
        good' = Set.insert sid (Set.union g nowGood)
        bad' = Set.delete sid (Set.difference b nowGood)
      in
        Dl3057Acc sid good' bad'

  recurseGood bad (StageId cur) =
    let
      g1 = Set.filter (\(StageId s) -> s.name == cur.src) bad
      b1 = Set.difference bad g1
    in
      if Set.isEmpty g1 then g1
      else foldl (\acc next -> Set.union acc (recurseGood b1 next)) g1 (Array.fromFoldable g1)

  markFailures st = case st.state of
    Dl3057Empty -> st.failures
    Dl3057Acc _ _ b ->
      st.failures <> map (\(StageId s) -> { code, severity, message, line: s.line }) (Array.fromFoldable b)

-- DL3061: Invalid instruction order.
dl3061 :: forall a. Rule a
dl3061 = customRule step false
  where
  code = "DL3061"
  severity = DLErrorC
  message = "Invalid instruction order. Dockerfile must begin with `FROM`, `ARG` or comment."

  step line st = case _ of
    From _ -> st { state = true }
    Comment _ -> st
    Pragma _ -> st
    Arg _ _ -> st
    _ ->
      if st.state then st
      else st { failures = Array.snoc st.failures { code, severity, message, line } }

-- DL3063: stage name should not be a reserved word
dl3063 :: forall a. Rule a
dl3063 = simpleRule "DL3063" DLWarningC "stage name should not be a reserved word" check
  where
  check = case _ of
    From (BaseImage { alias: Just als }) -> als /= "scratch" && als /= "context"
    _ -> true

-- DL3064: Potentially sensitive data should not be used in ARG or ENV
dl3064 :: forall a. Rule a
dl3064 instrs = dl3064Base instrs <> onbuild dl3064Base instrs

dl3064Base :: forall a. Rule a
dl3064Base = simpleRule "DL3064" DLWarningC
  "Potentially sensitive data should not be used in the `ARG` or `ENV` commands"
  check
  where
  check = case _ of
    Arg name _ -> not (isSensitive name)
    Env pairs -> not (Array.any (isSensitive <<< fst) pairs)
    _ -> true

  isSensitive name =
    let
      up = String.toUpper name
      lo = String.toLower name
    in
      not (endsWith "_FILE" up)
        && (Set.member up knownSensitiveNames || Array.any (\sub -> String.contains (String.Pattern sub) lo) suspiciousSubstrings)

  knownSensitiveNames = Set.fromFoldable
    [ "ACCESS_TOKEN"
    , "APPLICATION_KEY"
    , "APP_SECRET"
    , "AUTH_TOKEN"
    , "AWS_ACCESS_KEY_ID"
    , "AWS_SECRET_ACCESS_KEY"
    , "BITTREX_API_KEY"
    , "BITTREX_API_SECRET"
    , "CF_PASSWORD"
    , "CF_USERNAME"
    , "CIRCLE_TOKEN"
    , "CI_DEPLOY_PASSWORD"
    , "CI_DEPLOY_USER"
    , "DOCKERHUB_PASSWORD"
    , "DOCKER_EMAIL"
    , "DOCKER_PASSWORD"
    , "DOCKER_USERNAME"
    , "FACEBOOK_ACCESS_TOKEN"
    , "FACEBOOK_APP_SECRET"
    , "FIREBASE_API_TOKEN"
    , "FIREBASE_TOKEN"
    , "FOSSA_API_KEY"
    , "GH_ENTERPRISE_TOKEN"
    , "GH_TOKEN"
    , "GITHUB_ENTERPRISE_TOKEN"
    , "GITHUB_TOKEN"
    , "HEROKU_API_KEY"
    , "HEROKU_API_USER"
    , "NPM_AUTH_TOKEN"
    , "NPM_TOKEN"
    , "OKTA_CLIENT_TOKEN"
    , "OKTA_OAUTH2_CLIENTSECRET"
    , "OPENAI_API_KEY"
    , "OS_PASSWORD"
    , "OS_USERNAME"
    , "POSTGRES_PASSWORD"
    , "SLACK_TOKEN"
    , "STRIPE_API_KEY"
    , "VAULT_CLIENT_KEY"
    , "VAULT_TOKEN"
    ]

  suspiciousSubstrings =
    [ "api_key"
    , "client_key"
    , "password"
    , "private_key"
    , "privatekey"
    , "secret"
    , "token"
    , "username"
    ]

-- DL3065: Redundant --platform=$TARGETPLATFORM
dl3065 :: forall a. Rule a
dl3065 = simpleRule "DL3065" DLWarningC
  "Setting `FROM --platform` to predefined `$TARGETPLATFORM` in is redundant as this is the default behavior"
  check
  where
  check = case _ of
    From (BaseImage { platform: Just p }) ->
      p /= "$TARGETPLATFORM" && p /= "${TARGETPLATFORM}"
    _ -> true

-- DL3066: Non-numeric user-id may not be resolvable by host system
data Dl3066Acc
  = Dl3066Empty
  | Dl3066Acc
      { stageLine :: LineNumber
      , lines :: Map.Map LineNumber LineNumber
      , args :: Set.Set String
      }

dl3066 :: forall a. Rule a
dl3066 = veryCustomRule step Dl3066Empty mark
  where
  code = "DL3066"
  severity = DLInfoC
  message = "Non-numeric user-id may not be resolvable by host system"

  step line st = case _ of
    From _ -> st { state = rememberStage line (forgetStage st.state) }
    User u ->
      let uid = getUid u
      in if CU.length uid > 0 && Array.all isAsciiDigit (CU.toCharArray uid) then
           st { state = forgetStage st.state }
         else if uidIsDefinedArg st.state u then
           st { state = forgetStage st.state }
         else
           st { state = rememberLine line st.state }
    Arg arg _ -> st { state = registerArg arg st.state }
    Env pairs -> st { state = foldl (\acc (Tuple k _) -> registerArg k acc) st.state pairs }
    _ -> st

  mark st = case st.state of
    Dl3066Empty -> st.failures
    Dl3066Acc acc ->
      st.failures <> map (\l -> { code, severity, message, line: l }) (Array.fromFoldable (Map.values acc.lines))

  rememberStage line = case _ of
    Dl3066Empty -> Dl3066Acc { stageLine: line, lines: Map.empty, args: Set.empty }
    Dl3066Acc acc -> Dl3066Acc (acc { stageLine = line })

  forgetStage = case _ of
    Dl3066Empty -> Dl3066Empty
    Dl3066Acc acc -> Dl3066Acc (acc { lines = Map.delete acc.stageLine acc.lines })

  rememberLine line = case _ of
    Dl3066Empty -> Dl3066Acc { stageLine: 0, lines: Map.singleton 0 line, args: Set.empty }
    Dl3066Acc acc -> Dl3066Acc (acc { lines = Map.insert acc.stageLine line acc.lines })

  registerArg arg = case _ of
    Dl3066Empty -> Dl3066Acc { stageLine: 0, lines: Map.empty, args: Set.singleton arg }
    Dl3066Acc acc -> Dl3066Acc (acc { args = Set.insert arg acc.args })

  getUid t = case String.indexOf (String.Pattern ":") t of
    Just idx -> CU.take idx t
    Nothing -> t

  uidIsDefinedArg st u = case st of
    Dl3066Empty -> false
    Dl3066Acc acc -> any (\var -> varInUid var u) (Array.fromFoldable acc.args)

  varInUid var uid =
    String.contains (String.Pattern ("${" <> var <> "}")) uid
      || any (\part -> takeName part == var) (Array.drop 1 (String.split (String.Pattern "$") uid))

  takeName s =
    CU.fromCharArray (Array.takeWhile (\c -> c == '_' || isAsciiAlphaNum c) (CU.toCharArray s))

-- DL3067: Do not copy an entire filesystem from another stage
dl3067 :: forall a. Rule a
dl3067 = simpleRule "DL3067" DLWarningC
  "Do not copy an entire filesystem from another stage"
  check
  where
  check = case _ of
    Copy { sources, target } (CopyFlags { from: Just _ }) ->
      not (Array.any (\s -> dropQuotes s == "/") sources && dropQuotes target == "/")
    _ -> true

-- DL4000: MAINTAINER is deprecated
dl4000 :: forall a. Rule a
dl4000 = simpleRule "DL4000" DLErrorC "MAINTAINER is deprecated" check
  where
  check = case _ of
    Maintainer _ -> false
    _ -> true

-- DL4003: Multiple `CMD` instructions
dl4003 :: forall a. Rule a
dl4003 = customRule step false
  where
  code = "DL4003"
  severity = DLWarningC
  message = "Multiple `CMD` instructions found. If you list more than one `CMD` then only the last `CMD` will take effect"

  step line st = case _ of
    From _ -> st { state = false }
    Cmd _ ->
      if not st.state then st { state = true }
      else st { failures = Array.snoc st.failures { code, severity, message, line } }
    _ -> st

-- DL4004: Multiple `ENTRYPOINT` instructions
dl4004 :: forall a. Rule a
dl4004 = customRule step false
  where
  code = "DL4004"
  severity = DLErrorC
  message = "Multiple `ENTRYPOINT` instructions found. If you list more than one `ENTRYPOINT` then only the last `ENTRYPOINT` will take effect"

  step line st = case _ of
    From _ -> st { state = false }
    Entrypoint _ ->
      if not st.state then st { state = true }
      else st { failures = Array.snoc st.failures { code, severity, message, line } }
    _ -> st
