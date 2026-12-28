module Hadolint.Rules.PackageManagers
  ( dl3008
  , dl3009
  , dl3013
  , dl3014
  , dl3015
  , dl3016
  , dl3018
  , dl3019
  , dl3028
  , dl3030
  , dl3032
  , dl3033
  , dl3034
  , dl3035
  , dl3036
  , dl3037
  , dl3038
  , dl3040
  , dl3041
  , dl3042
  , dl3060
  , dl3062
  , dl3068
  , dl3069
  , dl3070
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, elem, notElem)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..), fst)
import Hadolint.Ast (BaseImage(..), Image(..), Instruction(..), LineNumber, RunFlags)
import Hadolint.Rule
  ( DLSeverity(..)
  , Rule
  , customRule
  , endsWith
  , foldArguments
  , hasCacheOrTmpfsMountWith
  , isAsciiDigit
  , isAsciiLower
  , isAsciiUpper
  , onbuild
  , simpleRule
  , startsWith
  , veryCustomRule
  )
import Hadolint.Shell (Command, ParsedShell)
import Hadolint.Shell as Shell

-- DL3008: Pin versions in apt get install
dl3008 :: Rule ParsedShell
dl3008 instrs = dl3008Base instrs <> onbuild dl3008Base instrs

dl3008Base :: Rule ParsedShell
dl3008Base = simpleRule "DL3008" DLWarningC
  "Pin versions in apt get install. Instead of `apt-get install <package>` use `apt-get install <package>=<version>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Array.all versionFixed <<< aptGetPackages) args
    _ -> true
  versionFixed pkg =
    String.contains (String.Pattern "=") pkg
      || String.contains (String.Pattern "/") pkg
      || endsWith ".deb" pkg
  aptGetPackages ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdHasArgs "apt-get" [ "install" ] cmd then
            Array.filter (_ /= "install") (Shell.getArgsNoFlags (Shell.dropFlagArg [ "t", "target-release" ] cmd))
          else []
      )
      ps.presentCommands

-- DL3009: Delete the apt lists after installing something
data Dl3009Acc
  = Dl3009Empty
  | Dl3009Acc
      { lastFrom :: BaseImage
      , dockerClean :: Boolean
      , stages :: Map.Map String LineNumber
      , forgets :: Map.Map LineNumber BaseImage
      }

scratchBase :: BaseImage
scratchBase = BaseImage
  { image: Image { registryName: Nothing, imageName: "scratch" }
  , tag: Nothing
  , digest: Nothing
  , alias: Nothing
  , platform: Nothing
  }

dl3009 :: Rule ParsedShell
dl3009 instrs = dl3009Base instrs <> onbuild dl3009Base instrs

dl3009Base :: Rule ParsedShell
dl3009Base = veryCustomRule step Dl3009Empty markFailures
  where
  code = "DL3009"
  severity = DLInfoC
  message = "Delete the apt lists (/var/lib/apt/lists) after installing something"

  step line st = case _ of
    From bi -> st { state = rememberStage line bi st.state }
    Run args flags ->
      if not (foldArguments forgotToCleanup args) then
        if foldArguments disabledDockerClean args then
          st { state = rememberDockerClean st.state }
        else st
      else if hasCacheOrTmpfsMountWith "/var/lib/apt/lists" flags then st
      else if hasCacheOrTmpfsMountWith "/var/lib/apt" flags && hasCacheOrTmpfsMountWith "/var/cache/apt" flags then st
      else st { state = rememberLine line st.state }
    _ -> st

  rememberStage line bi@(BaseImage { image: Image { imageName } }) = case _ of
    Dl3009Empty -> Dl3009Acc { lastFrom: bi, dockerClean: true, stages: Map.singleton imageName line, forgets: Map.empty }
    Dl3009Acc acc -> Dl3009Acc { lastFrom: bi, dockerClean: true, stages: Map.insert imageName line acc.stages, forgets: acc.forgets }

  rememberLine line = case _ of
    Dl3009Empty -> Dl3009Acc { lastFrom: scratchBase, dockerClean: true, stages: Map.empty, forgets: Map.singleton line scratchBase }
    Dl3009Acc acc -> Dl3009Acc (acc { forgets = Map.insert line acc.lastFrom acc.forgets })

  rememberDockerClean = case _ of
    Dl3009Empty -> Dl3009Acc { lastFrom: scratchBase, dockerClean: false, stages: Map.empty, forgets: Map.empty }
    Dl3009Acc acc -> Dl3009Acc (acc { dockerClean = false })

  markFailures st = case st.state of
    Dl3009Empty -> st.failures
    Dl3009Acc acc ->
      let
        entries = Map.toUnfoldable acc.forgets :: Array (Tuple LineNumber BaseImage)
        emitted = Array.mapMaybe
          ( \(Tuple line bi@(BaseImage { alias })) ->
              if bi == acc.lastFrom then Just { code, severity, message, line }
              else case alias of
                Just als | Map.member als acc.stages -> Just { code, severity, message, line }
                _ -> Nothing
          )
          entries
      in
        st.failures <> emitted

  forgotToCleanup ps = hasUpdate ps && not (hasCleanup ps)

  hasUpdate ps = Array.any
    ( \cmd ->
        Shell.cmdHasArgs "apt" [ "update" ] cmd
          || Shell.cmdHasArgs "apt-get" [ "update" ] cmd
          || Shell.cmdHasArgs "aptitude" [ "update" ] cmd
    )
    ps.presentCommands

  hasCleanup ps =
    Array.any (Shell.isRecursiveRemoval [ "/var/lib/apt/lists", "/var/lib/apt/lists/", "/var/lib/apt/lists/*" ]) ps.presentCommands
      || Array.any isAptDistClean ps.presentCommands

  isAptDistClean cmd =
    Shell.cmdHasArgs "apt-get" [ "distclean" ] cmd
      || Shell.cmdHasArgs "apt-get" [ "dist-clean" ] cmd
      || Shell.cmdHasArgs "apt" [ "distclean" ] cmd
      || Shell.cmdHasArgs "apt" [ "dist-clean" ] cmd

  disabledDockerClean ps =
    Array.any (Shell.cmdHasArgs "rm" [ "/etc/apt/apt.conf.d/docker-clean" ]) ps.presentCommands
      || Array.any (Shell.cmdHasArgs "echo" [ "'Binary::apt::APT::Keep-Downloaded-Packages \"true\";'" ]) ps.presentCommands

-- DL3013: Pin versions in pip
dl3013 :: Rule ParsedShell
dl3013 instrs = dl3013Base instrs <> onbuild dl3013Base instrs

dl3013Base :: Rule ParsedShell
dl3013Base = simpleRule "DL3013" DLWarningC
  "Pin versions in pip. Instead of `pip install <package>` use `pip install <package>==<version>` or `pip install --requirement <requirements file>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotToPin) args
    _ -> true

  forgotToPin cmd =
    Shell.isPipInstall cmd
      && not (requirementInstall cmd)
      && not (hasBuildConstraint cmd)
      && not (Array.all versionFixed (pipPackages cmd))

  requirementInstall cmd =
    let a = Shell.getArgs cmd
    in elem "--requirement" a || elem "-r" a || elem "." a

  hasBuildConstraint cmd = Shell.hasFlag "constraint" cmd || Shell.hasFlag "c" cmd

  versionFixed pkg =
    hasVersionSymbol pkg
      || (isVcs pkg && String.contains (String.Pattern "@") pkg)
      || endsWith ".whl" pkg || endsWith ".tar.gz" pkg
      || (not (isVcs pkg) && (String.contains (String.Pattern "/") pkg || startsWith "." pkg))

  hasVersionSymbol pkg =
    any (\s -> String.contains (String.Pattern s) pkg) [ "==", ">=", "<=", ">", "<", "!=", "~=", "===" ]

  isVcs pkg = any (\s -> startsWith s pkg) vcsSchemes

  vcsSchemes =
    [ "git+file", "git+https", "git+ssh", "git+http", "git+git", "git"
    , "hg+file", "hg+http", "hg+https", "hg+ssh", "hg+static-http"
    , "svn", "svn+svn", "svn+http", "svn+https", "svn+ssh"
    , "bzr+http", "bzr+https", "bzr+ssh", "bzr+sftp", "bzr+ftp", "bzr+lp"
    ]

  pipPackages cmd =
    stripInstallPrefix (Shell.getArgsNoFlags (Shell.dropFlagArg pipValueFlags cmd))

  stripInstallPrefix xs = Array.dropWhile (_ == "install") (Array.dropWhile (_ /= "install") xs)

  pipValueFlags =
    [ "abi", "all-releases", "b", "build", "build-constraint", "C", "cache-dir"
    , "cert", "client-cert", "config-settings", "e", "editable", "exists-action"
    , "extra-index-url", "f", "find-links", "group", "i", "index-url", "implementation"
    , "keyring-provider", "log", "no-binary", "only-binary", "only-final", "platform"
    , "prefix", "progress-bar", "proxy", "python", "python-version", "refresh-package"
    , "report", "requirements-from-script", "resume-retries", "retries", "root"
    , "root-user-action", "src", "t", "target", "timeout", "trusted-host"
    , "upgrade-strategy", "uploaded-prior-to", "use-deprecated", "use-feature"
    ]

-- DL3014: Use the `-y` switch for apt-get install
dl3014 :: Rule ParsedShell
dl3014 instrs = dl3014Base instrs <> onbuild dl3014Base instrs

dl3014Base :: Rule ParsedShell
dl3014Base = simpleRule "DL3014" DLWarningC
  "Use the `-y` switch to avoid manual input `apt-get -y install <package>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotYes) args
    _ -> true
  forgotYes cmd = Shell.cmdHasArgs "apt-get" [ "install" ] cmd && not (hasYes cmd)
  hasYes cmd =
    Shell.hasAnyFlag [ "y", "yes", "qq", "assume-yes" ] cmd
      || Shell.countFlag "q" cmd == 2
      || Shell.countFlag "quiet" cmd == 2
      || elem "-q=2" (Shell.getArgs cmd)

-- DL3015: Avoid additional packages by specifying `--no-install-recommends`
dl3015 :: Rule ParsedShell
dl3015 instrs = dl3015Base instrs <> onbuild dl3015Base instrs

dl3015Base :: Rule ParsedShell
dl3015Base = simpleRule "DL3015" DLInfoC
  "Avoid additional packages by specifying `--no-install-recommends`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotNoRec) args
    _ -> true
  forgotNoRec cmd =
    Shell.cmdHasArgs "apt-get" [ "install" ] cmd
      && not (Shell.hasFlag "no-install-recommends" cmd || Shell.hasArg "APT::Install-Recommends=false" cmd)

-- DL3016: Pin versions in npm
dl3016 :: Rule ParsedShell
dl3016 instrs = dl3016Base instrs <> onbuild dl3016Base instrs

dl3016Base :: Rule ParsedShell
dl3016Base = simpleRule "DL3016" DLWarningC
  "Pin versions in npm. Instead of `npm install <package>` use `npm install <package>@<version>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotPin) args
    _ -> true
  forgotPin cmd =
    Shell.cmdHasArgs "npm" [ "install" ] cmd
      && installIsFirst cmd
      && not (Array.all versionFixed (npmPackages cmd))

  installIsFirst cmd =
    Array.index (Shell.getArgsNoFlags (Shell.dropFlagArg npmIgnoreFlags cmd)) 0 == Just "install"

  npmPackages cmd =
    let xs = Shell.getArgsNoFlags (Shell.dropFlagArg npmIgnoreFlags cmd)
    in Array.dropWhile (_ == "install") (Array.dropWhile (_ /= "install") xs)

  versionFixed pkg
    | any (\p -> startsWith p pkg) [ "git://", "git+ssh://", "git+http://", "git+https://" ] =
        String.contains (String.Pattern "#") pkg
    | any (\s -> endsWith s pkg) [ ".tar", ".tar.gz", ".tgz" ] = true
    | any (\p -> startsWith p pkg) [ "/", "./", "../", "~/" ] = true
    | otherwise =
        let
          body =
            if startsWith "@" pkg then
              case String.indexOf (String.Pattern "/") pkg of
                Just idx -> CU.drop idx pkg
                Nothing -> ""
            else pkg
        in
          String.contains (String.Pattern "@") body

  npmIgnoreFlags =
    [ "audit-level", "before", "C", "cache", "cafile", "cpu", "fetch-retries"
    , "fetch-retry-maxtimeout", "fetch-retry-mintimeout", "fetch-timeout"
    , "globalconfig", "https-proxy", "include", "install-strategy", "libc"
    , "loglevel", "maxsockets", "noproxy", "omit", "only", "os", "prefix"
    , "proxy", "registry", "script-shell", "tag", "userconfig", "w", "workspace"
    ]

-- DL3018: Pin versions in apk add
dl3018 :: Rule ParsedShell
dl3018 instrs = dl3018Base instrs <> onbuild dl3018Base instrs

dl3018Base :: Rule ParsedShell
dl3018Base = simpleRule "DL3018" DLWarningC
  "Pin versions in apk add. Instead of `apk add <package>` use `apk add <package>=<version>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Array.all (\p -> versionFixed p || endsWith ".apk" p) <<< apkPackages) args
    _ -> true
  versionFixed p = any (\s -> String.contains (String.Pattern s) p) [ "=", "~", ">", "<" ]
  apkPackages ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdHasArgs "apk" [ "add" ] cmd then
            Array.filter (_ /= "add") (Shell.getArgsNoFlags (Shell.dropFlagArg [ "t", "virtual", "repository", "X" ] cmd))
          else []
      )
      ps.presentCommands

-- DL3019: Use `--no-cache` with apk add
dl3019 :: Rule ParsedShell
dl3019 instrs = dl3019Base instrs <> onbuild dl3019Base instrs

dl3019Base :: Rule ParsedShell
dl3019Base = simpleRule "DL3019" DLInfoC
  "Use the `--no-cache` switch to avoid the need to use `--update` and remove `/var/cache/apk/*` when done installing packages"
  check
  where
  check = case _ of
    Run args flags ->
      hasCacheOrTmpfsMountWith "/var/cache/apk" flags
        || foldArguments (Shell.noCommands forgotCache) args
    _ -> true
  forgotCache cmd = Shell.cmdHasArgs "apk" [ "add" ] cmd && not (Shell.hasFlag "no-cache" cmd)

-- DL3028: Pin versions in gem install
dl3028 :: Rule ParsedShell
dl3028 instrs = dl3028Base instrs <> onbuild dl3028Base instrs

dl3028Base :: Rule ParsedShell
dl3028Base = simpleRule "DL3028" DLWarningC
  "Pin versions in gem install. Instead of `gem install <gem>` use `gem install <gem>:<version>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Array.all (String.contains (String.Pattern ":")) <<< gems) args
    _ -> true

  gems ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdHasArgs "gem" [ "install", "i" ] cmd
            && not (Shell.cmdHasArgs "gem" [ "-v" ] cmd)
            && not (Shell.cmdHasArgs "gem" [ "--version" ] cmd)
            && not (Shell.cmdHasPrefixArg "gem" "--version=" cmd)
          then
            let
              args = Array.takeWhile (_ /= "--") (Shell.getArgs cmd)
              cleaned = removeGemOptions args 0 (Array.length args) []
            in
              Array.filter (\a -> a /= "install" && a /= "i") cleaned
          else []
      )
      ps.presentCommands

  removeGemOptions args i len acc
    | i >= len = acc
    | otherwise = case Array.index args i of
        Nothing -> acc
        Just x ->
          if x == "--" || takesNoValue x then removeGemOptions args (i + 1) len acc
          else if startsWith "-" x then removeGemOptions args (i + 2) len acc
          else removeGemOptions args (i + 1) len (Array.snoc acc x)

  takesNoValue opt =
    String.contains (String.Pattern "=") opt
      || startsWith "--no-" opt
      || Set.member opt gemOptionsWithoutValue

  gemOptionsWithoutValue = Set.fromFoldable
    [ "-b", "-E", "-f", "-l", "-N", "-q", "-r", "-u", "-V", "-w"
    , "--backtrace", "--both", "--build-extension", "--clear-sources"
    , "--conservative", "--debug", "--default", "--development"
    , "--development-all", "--env-shebang", "--explain", "--force"
    , "--format-executable", "--ignore-dependencies", "--install-plugin"
    , "--local", "--lock", "--minimal-deps", "--norc"
    , "--post-install-message", "--pre", "--prerelease", "--quiet"
    , "--remote", "--silent", "--suggestions", "--update-sources"
    , "--user-install", "--vendor", "--verbose", "--wrappers"
    ]

-- DL3030: yum install -y
dl3030 :: Rule ParsedShell
dl3030 instrs = dl3030Base instrs <> onbuild dl3030Base instrs

dl3030Base :: Rule ParsedShell
dl3030Base = simpleRule "DL3030" DLWarningC
  "Use the -y switch to avoid manual input `yum install -y <package>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotYes) args
    _ -> true
  forgotYes cmd =
    Shell.cmdHasArgs "yum" [ "install", "groupinstall", "localinstall" ] cmd
      && not (Shell.hasAnyFlag [ "y", "assumeyes" ] cmd)

-- DL3032: yum clean all missing
dl3032 :: Rule ParsedShell
dl3032 instrs = dl3032Base instrs <> onbuild dl3032Base instrs

dl3032Base :: Rule ParsedShell
dl3032Base = simpleRule "DL3032" DLWarningC
  "`yum clean all` missing after yum command."
  check
  where
  check = case _ of
    Run args _ ->
      foldArguments (Shell.noCommands yumInstall) args
        || ( case foldArguments (Shell.findCommandIndex yumInstall) args, foldArguments (Shell.findCommandIndex yumClean) args of
               Just i, Just c -> i < c
               _, _ -> false
           )
    _ -> true
  yumInstall = Shell.cmdHasArgs "yum" [ "install" ]
  yumClean cmd =
    Shell.cmdHasAllArgs "yum" [ "clean", "all" ] cmd
      || Shell.isRecursiveRemoval [ "/var/cache/yum", "/var/cache/yum/", "/var/cache/yum/*" ] cmd

-- Shared stage ENV/ARG accumulator for DL3033 (yum) and DL3041 (dnf)
data RpmAcc
  = RpmEmpty
  | RpmAcc
      { stageIdx :: Int
      , stageAliases :: Map.Map Int String
      , envs :: Map.Map Int (Set.Set String)
      , args :: Set.Set String
      }

rpmRegisterEnvs :: Array (Tuple String String) -> RpmAcc -> RpmAcc
rpmRegisterEnvs pairs = case _ of
  RpmEmpty ->
    RpmAcc
      { stageIdx: 0
      , stageAliases: Map.singleton 0 ""
      , envs: Map.singleton 0 (Set.fromFoldable (map fst pairs))
      , args: Set.empty
      }
  RpmAcc acc ->
    let
      newKeys = Set.fromFoldable (map fst pairs)
      cur = fromMaybe Set.empty (Map.lookup acc.stageIdx acc.envs)
    in
      RpmAcc (acc { envs = Map.insert acc.stageIdx (Set.union cur newKeys) acc.envs })

rpmRegisterArg :: String -> RpmAcc -> RpmAcc
rpmRegisterArg arg = case _ of
  RpmEmpty ->
    RpmAcc
      { stageIdx: 0
      , stageAliases: Map.singleton 0 ""
      , envs: Map.singleton 0 Set.empty
      , args: Set.singleton arg
      }
  RpmAcc acc -> RpmAcc (acc { args = Set.insert arg acc.args })

rpmNewStage :: BaseImage -> RpmAcc -> RpmAcc
rpmNewStage (BaseImage { image: Image { imageName }, alias }) = case _ of
  RpmEmpty ->
    RpmAcc
      { stageIdx: 1
      , stageAliases: Map.singleton 1 (fromMaybe "" alias)
      , envs: Map.singleton 1 Set.empty
      , args: Set.empty
      }
  RpmAcc acc ->
    let
      nextIdx = acc.stageIdx + 1
      entries = Map.toUnfoldable acc.stageAliases :: Array (Tuple Int String)
      parentIdx = case Array.find (\(Tuple _ name) -> name == imageName) entries of
        Just (Tuple idx _) -> idx
        Nothing -> nextIdx
      parentEnv = fromMaybe Set.empty (Map.lookup parentIdx acc.envs)
    in
      RpmAcc
        { stageIdx: nextIdx
        , stageAliases: Map.insert nextIdx (fromMaybe "" alias) acc.stageAliases
        , envs: Map.insert nextIdx parentEnv acc.envs
        , args: acc.args
        }

rpmEnvDefined :: RpmAcc -> String -> Boolean
rpmEnvDefined RpmEmpty _ = false
rpmEnvDefined (RpmAcc acc) pkg =
  let
    thisStage = fromMaybe Set.empty (Map.lookup acc.stageIdx acc.envs)
    varIn v = String.contains (String.Pattern ("${" <> v <> "}")) pkg
  in
    any varIn (Array.fromFoldable thisStage) || any varIn (Array.fromFoldable acc.args)

rpmIsVersionLike :: Boolean -> Array String -> Boolean
rpmIsVersionLike allowStar parts =
  not (Array.null parts)
    && Array.all partIsValid parts
    && Array.any partStartsWithDigit parts
  where
  partIsValid p = Array.all isVerChar (CU.toCharArray p)
  partStartsWithDigit p = case CU.charAt 0 p of
    Just c -> isAsciiDigit c
    Nothing -> false
  isVerChar c =
    isAsciiDigit c || isAsciiUpper c || isAsciiLower c
      || c == '.' || c == '~' || c == '^' || c == '_' || c == ':' || c == '+'
      || (allowStar && c == '*')

-- DL3033: Specify version with `yum install -y <package>-<version>`.
dl3033 :: Rule ParsedShell
dl3033 instrs = dl3033Base instrs <> onbuild dl3033Base instrs

dl3033Base :: Rule ParsedShell
dl3033Base = customRule step RpmEmpty
  where
  code = "DL3033"
  severity = DLWarningC
  message = "Specify version with `yum install -y <package>-<version>`."

  step line st = case _ of
    Run args _ ->
      if foldArguments (Array.all (pkgVersionFixed st.state) <<< yumPackages) args
        && foldArguments (Array.all (String.contains (String.Pattern ":")) <<< yumModules) args
      then st
      else st { failures = Array.snoc st.failures { code, severity, message, line } }
    Env pairs -> st { state = rpmRegisterEnvs pairs st.state }
    Arg arg _ -> st { state = rpmRegisterArg arg st.state }
    From bi -> st { state = rpmNewStage bi st.state }
    _ -> st

  pkgVersionFixed acc pkg =
    let parts = String.split (String.Pattern "-") pkg
    in if Array.length parts <= 1 then false
       else if endsWith ".rpm" pkg then true
       else if String.contains (String.Pattern "$") pkg then rpmEnvDefined acc pkg
       else rpmIsVersionLike false (Array.drop 1 parts)

  yumPackages ps =
    Array.concatMap
      ( \cmd ->
          if not (Shell.cmdHasArgs "yum" [ "module" ] cmd) then installFilter cmd else []
      )
      ps.presentCommands

  yumModules ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdHasArgs "yum" [ "module" ] cmd then installFilter cmd else []
      )
      ps.presentCommands

  installFilter cmd =
    if Shell.cmdHasArgs "yum" [ "install" ] cmd then
      Array.filter (\a -> a /= "install" && a /= "module") (Shell.getArgsNoFlags cmd)
    else []

-- DL3034: Non-interactive switch missing from zypper
dl3034 :: Rule ParsedShell
dl3034 instrs = dl3034Base instrs <> onbuild dl3034Base instrs

dl3034Base :: Rule ParsedShell
dl3034Base = simpleRule "DL3034" DLWarningC
  "Non-interactive switch missing from `zypper` command: `zypper install -y`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotYes) args
    _ -> true
  forgotYes cmd =
    Shell.cmdHasArgs "zypper" [ "install", "in", "remove", "rm", "source-install", "si", "patch" ] cmd
      && not (Shell.hasAnyFlag [ "non-interactive", "n", "no-confirm", "y" ] cmd)

-- DL3035: Do not use `zypper dist-upgrade`.
dl3035 :: Rule ParsedShell
dl3035 instrs = dl3035Base instrs <> onbuild dl3035Base instrs

dl3035Base :: Rule ParsedShell
dl3035Base = simpleRule "DL3035" DLWarningC "Do not use `zypper dist-upgrade`." check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands (Shell.cmdHasArgs "zypper" [ "dist-upgrade", "dup" ])) args
    _ -> true

-- DL3036: `zypper clean` missing after zypper use.
dl3036 :: Rule ParsedShell
dl3036 instrs = dl3036Base instrs <> onbuild dl3036Base instrs

dl3036Base :: Rule ParsedShell
dl3036Base = simpleRule "DL3036" DLWarningC "`zypper clean` missing after zypper use." check
  where
  check = case _ of
    Run args flags ->
      foldArguments (Shell.noCommands zypperInstall) args
        || hasCacheOrTmpfsMountWith "/var/cache/zypp" flags
        || ( case foldArguments (Shell.findCommandIndex zypperInstall) args, foldArguments (Shell.findCommandIndex zypperClean) args of
               Just i, Just c -> i < c
               _, _ -> false
           )
    _ -> true
  zypperInstall = Shell.cmdHasArgs "zypper" [ "install", "in" ]
  zypperClean = Shell.cmdHasArgs "zypper" [ "clean", "cc" ]

-- DL3037: Specify version with `zypper install -y <package>=<version>`.
dl3037 :: Rule ParsedShell
dl3037 instrs = dl3037Base instrs <> onbuild dl3037Base instrs

dl3037Base :: Rule ParsedShell
dl3037Base = simpleRule "DL3037" DLWarningC
  "Specify version with `zypper install -y <package>=<version>`."
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Array.all versionFixed <<< zypperPkgs) args
    _ -> true
  versionFixed p =
    String.contains (String.Pattern "=") p
      || String.contains (String.Pattern ">=") p
      || String.contains (String.Pattern ">") p
      || String.contains (String.Pattern "<=") p
      || String.contains (String.Pattern "<") p
      || endsWith ".rpm" p
  zypperPkgs ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdHasArgs "zypper" [ "install", "in" ] cmd then
            Array.filter (\a -> a /= "install" && a /= "in") (Shell.getArgsNoFlags cmd)
          else []
      )
      ps.presentCommands

-- DL3038: Use -y with dnf/microdnf
dl3038 :: Rule ParsedShell
dl3038 instrs = dl3038Base instrs <> onbuild dl3038Base instrs

dl3038Base :: Rule ParsedShell
dl3038Base = simpleRule "DL3038" DLWarningC
  "Use the -y switch to avoid manual input `dnf install -y <package>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotYes) args
    _ -> true
  forgotYes cmd =
    Shell.cmdsHaveArgs [ "dnf", "microdnf" ] [ "install", "groupinstall", "localinstall" ] cmd
      && not (Shell.hasAnyFlag [ "y", "assumeyes" ] cmd)

-- DL3040: `dnf clean all` missing after dnf command.
dl3040 :: Rule ParsedShell
dl3040 instrs = dl3040Base instrs <> onbuild dl3040Base instrs

dl3040Base :: Rule ParsedShell
dl3040Base = simpleRule "DL3040" DLWarningC "`dnf clean all` missing after dnf command." check
  where
  check = case _ of
    Run args flags ->
      Array.all (checkMissingClean args) dnfCmds
        || hasCacheOrTmpfsMountWith "/var/cache/libdnf5" flags
        || hasCacheOrTmpfsMountWith ".cache/libdnf5" flags
    _ -> true

  dnfCmds = [ "dnf", "microdnf" ]
  installCmds = [ "install", "in", "upgrade", "up", "upgrade-minimal", "up-min", "reinstall", "rei" ]

  checkMissingClean args cmdName =
    foldArguments (Shell.noCommands (dnfInstall cmdName)) args
      || ( case foldArguments (Shell.findCommandIndex (dnfInstall cmdName)) args, foldArguments (Shell.findCommandIndex (dnfClean cmdName)) args of
             Just i, Just c -> i < c
             _, _ -> false
         )

  dnfInstall cmdName cmd = elem cmdName dnfCmds && Shell.cmdHasArgs cmdName installCmds cmd
  dnfClean cmdName cmd =
    Shell.cmdHasAllArgs cmdName [ "clean", "all" ] cmd
      || Shell.isRecursiveRemoval [ "/var/cache/libdnf5", "/var/cache/libdnf5/", "/var/cache/libdnf5/*", "/var/cache/libdnf5*" ] cmd

-- DL3041: Specify version with `dnf install -y <package>-<version>`.
dl3041 :: Rule ParsedShell
dl3041 instrs = dl3041Base instrs <> onbuild dl3041Base instrs

dl3041Base :: Rule ParsedShell
dl3041Base = customRule step RpmEmpty
  where
  code = "DL3041"
  severity = DLWarningC
  message = "Specify version with `dnf install -y <package>-<version>`."

  dnfCmds = [ "dnf", "microdnf" ]
  flagsWithValue =
    [ "c", "config", "comment", "d", "debuglevel", "destdir", "disableplugin"
    , "disablerepo", "downloaddir", "e", "enableplugin", "enablerepo", "errorlevel"
    , "exclude", "forcearch", "installroot", "R", "randomwait", "releasever"
    , "repo", "repofrompath", "repoid", "setopt", "x"
    ]

  step line st = case _ of
    Run args _ ->
      if foldArguments (Array.all (pkgVersionFixed st.state) <<< dnfPackages) args
        && foldArguments (Array.all (String.contains (String.Pattern ":")) <<< dnfModules) args
      then st
      else st { failures = Array.snoc st.failures { code, severity, message, line } }
    Env pairs -> st { state = rpmRegisterEnvs pairs st.state }
    Arg arg _ -> st { state = rpmRegisterArg arg st.state }
    From bi -> st { state = rpmNewStage bi st.state }
    _ -> st

  pkgVersionFixed acc pkg =
    let parts = String.split (String.Pattern "-") pkg
    in if Array.length parts <= 1 then false
       else if endsWith ".rpm" pkg then true
       else if String.contains (String.Pattern "$") pkg then rpmEnvDefined acc pkg
       else rpmIsVersionLike true (Array.drop 1 parts)

  dnfPackages ps =
    Array.concatMap
      ( \cmd ->
          if not (Shell.cmdsHaveArgs dnfCmds [ "module", "group" ] cmd) then installFilter cmd else []
      )
      ps.presentCommands

  dnfModules ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdsHaveArgs dnfCmds [ "module" ] cmd then installFilter cmd else []
      )
      ps.presentCommands

  installFilter cmd =
    if Shell.cmdsHaveArgs dnfCmds [ "install" ] cmd then
      Array.filter (\a -> a /= "install" && a /= "module") (Shell.getArgsNoFlags (Shell.dropFlagArg flagsWithValue cmd))
    else []

-- DL3042: Avoid use of cache directory with pip
data Dl3042Stage = Dl3042Named String | Dl3042None

derive instance eqDl3042Stage :: Eq Dl3042Stage
derive instance ordDl3042Stage :: Ord Dl3042Stage

data Dl3042Acc
  = Dl3042Empty
  | Dl3042Acc { current :: Dl3042Stage, noCacheMap :: Map.Map Dl3042Stage Boolean }

dl3042 :: Rule ParsedShell
dl3042 instrs = dl3042Base instrs <> onbuild dl3042Base instrs

dl3042Base :: Rule ParsedShell
dl3042Base = customRule step Dl3042Empty
  where
  code = "DL3042"
  severity = DLWarningC
  message = "Avoid use of cache directory with pip. Use `pip install --no-cache-dir <package>`"

  truthy = Set.fromFoldable [ "1", "true", "True", "TRUE", "on", "On", "ON", "yes", "Yes", "YES" ]

  step line st = case _ of
    From bi -> st { state = rememberStage bi st.state }
    Env pairs -> st { state = registerEnv pairs st.state }
    Run args flags ->
      let
        stageNoCache = case st.state of
          Dl3042Acc acc -> fromMaybe false (Map.lookup acc.current acc.noCacheMap)
          Dl3042Empty -> false
      in
        if stageNoCache
          || foldArguments pipNoCacheDirIsSet args
          || foldArguments (Shell.noCommands forgotNoCacheDir) args
          || hasCacheOrTmpfsMountWith ".cache/pip" flags
        then st
        else st { failures = Array.snoc st.failures { code, severity, message, line } }
    _ -> st

  forgotNoCacheDir cmd =
    Shell.isPipInstall cmd
      && not (elem "--no-cache-dir" (Shell.getArgs cmd))
      && not (isPipWrapper cmd)

  isPipWrapper :: Command -> Boolean
  isPipWrapper cmd = isWrapper "pipx" || isWrapper "pipenv"
    where
    args = Shell.getArgs cmd
    isWrapper w =
      String.contains (String.Pattern w) cmd.name
        || (startsWith "python" cmd.name && Shell.hasSubsequence [ "-m", w ] args)

  pipNoCacheDirIsSet ps =
    case String.indexOf (String.Pattern "PIP_NO_CACHE_DIR=") ps.original of
      Nothing -> false
      Just idx ->
        let afterEq = CU.drop (idx + 17) ps.original
        in any (\tv -> startsWith tv afterEq) (Array.fromFoldable truthy)

  rememberStage (BaseImage { alias, image: Image { imageName } }) = case _ of
    Dl3042Empty ->
      Dl3042Acc { current: Dl3042Named (fromMaybe imageName alias), noCacheMap: Map.empty }
    Dl3042Acc acc ->
      let
        cur = Dl3042Named (fromMaybe imageName alias)
        parentVal = fromMaybe false (Map.lookup (Dl3042Named imageName) acc.noCacheMap)
      in
        Dl3042Acc { current: cur, noCacheMap: Map.insert cur parentVal acc.noCacheMap }

  registerEnv pairs acc =
    if pipNoCacheDirSet pairs then
      case acc of
        Dl3042Empty -> Dl3042Acc { current: Dl3042None, noCacheMap: Map.singleton Dl3042None true }
        Dl3042Acc a -> Dl3042Acc (a { noCacheMap = Map.insert a.current true a.noCacheMap })
    else acc

  pipNoCacheDirSet pairs =
    case Array.find (\(Tuple k _) -> k == "PIP_NO_CACHE_DIR") pairs of
      Just (Tuple _ v) -> Set.member v truthy
      Nothing -> false

-- DL3060: `yarn cache clean` missing after `yarn install` was run.
data Dl3060Acc
  = Dl3060Empty
  | Dl3060Acc
      { current :: BaseImage
      , active :: Map.Map String LineNumber
      , inactive :: Map.Map LineNumber BaseImage
      }

dl3060 :: Rule ParsedShell
dl3060 instrs = dl3060Base instrs <> onbuild dl3060Base instrs

dl3060Base :: Rule ParsedShell
dl3060Base = veryCustomRule step Dl3060Empty markFailures
  where
  code = "DL3060"
  severity = DLInfoC
  message = "`yarn cache clean` missing after `yarn install` was run."

  step line st = case _ of
    From bi -> st { state = rememberStage line bi st.state }
    Run args flags ->
      if foldArguments (Shell.anyCommands yarnInstall) args
        && foldArguments (Shell.noCommands yarnCacheClean) args
        && not (hasYarnCacheMount flags)
      then st { state = rememberLine line st.state }
      else if foldArguments (Shell.anyCommands yarnInstall) args
        && foldArguments (Shell.anyCommands yarnCacheClean) args
        && foldArguments isCleanBeforeInstall args
      then st { state = rememberLine line st.state }
      else st
    _ -> st

  rememberStage line bi@(BaseImage { image: Image { imageName } }) = case _ of
    Dl3060Empty -> Dl3060Acc { current: bi, active: Map.singleton imageName line, inactive: Map.empty }
    Dl3060Acc acc -> Dl3060Acc { current: bi, active: Map.insert imageName line acc.active, inactive: acc.inactive }

  rememberLine line = case _ of
    Dl3060Empty -> Dl3060Acc { current: scratchBase, active: Map.empty, inactive: Map.singleton line scratchBase }
    Dl3060Acc acc -> Dl3060Acc (acc { inactive = Map.insert line acc.current acc.inactive })

  hasYarnCacheMount :: RunFlags -> Boolean
  hasYarnCacheMount flags =
    hasCacheOrTmpfsMountWith ".cache/yarn" flags
      || hasCacheOrTmpfsMountWith ".yarn/berry" flags

  yarnInstall = Shell.cmdHasArgs "yarn" [ "install" ]
  yarnCacheClean = Shell.cmdHasAllArgs "yarn" [ "cache", "clean" ]

  isCleanBeforeInstall ps =
    case Shell.findCommandIndex yarnCacheClean ps, Shell.findCommandIndex yarnInstall ps of
      Just c, Just i -> c < i
      _, _ -> false

  markFailures st = case st.state of
    Dl3060Empty -> st.failures
    Dl3060Acc acc ->
      let
        entries = Map.toUnfoldable acc.inactive :: Array (Tuple LineNumber BaseImage)
        emitted = Array.mapMaybe
          ( \(Tuple line bi@(BaseImage { alias })) ->
              if bi == acc.current then Just { code, severity, message, line }
              else case alias of
                Just als | Map.member als acc.active -> Just { code, severity, message, line }
                _ -> Nothing
          )
          entries
      in
        st.failures <> emitted

-- DL3062: Pin versions in go
dl3062 :: Rule ParsedShell
dl3062 instrs = dl3062Base instrs <> onbuild dl3062Base instrs

dl3062Base :: Rule ParsedShell
dl3062Base = simpleRule "DL3062" DLWarningC
  "Pin versions in go. Instead of `go install <package>` use `go install <package>@<version>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Array.all checkGoPkg <<< goPkgs) args
    _ -> true

  goPkgs ps =
    let r = runGoPkgs ps
    in if not (Array.null r) then r else getGoPkgs ps

  runGoPkgs ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdsHaveArgs [ "go" ] [ "run" ] cmd then
            Array.mapMaybe
              (\(Tuple idx a) -> if a /= "run" && idx <= 1 then Just a else Nothing)
              (Array.mapWithIndex Tuple (Shell.getArgsNoFlags cmd))
          else []
      )
      ps.presentCommands

  getGoPkgs ps =
    Array.concatMap
      ( \cmd ->
          if Shell.cmdsHaveArgs [ "go" ] [ "install", "get" ] cmd then
            Array.filter (\a -> notElem a [ "install", "get", "tool" ]) (Shell.getArgsNoFlags cmd)
          else []
      )
      ps.presentCommands

  checkGoPkg pkg =
    (pkg == "." || startsWith "/" pkg || startsWith "." pkg)
      || (String.contains (String.Pattern "@") pkg && not (endsWith "@latest" pkg || endsWith "@none" pkg))

-- DL3068: Pin versions in pecl
dl3068 :: Rule ParsedShell
dl3068 instrs = dl3068Base instrs <> onbuild dl3068Base instrs

dl3068Base :: Rule ParsedShell
dl3068Base = simpleRule "DL3068" DLWarningC
  "Pin versions in pecl. Instead of `pecl install <package>` use `pecl install <package>-<version>`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotPin) args
    _ -> true

  forgotPin cmd =
    Shell.cmdHasArgs "pecl" [ "install" ] cmd
      && Array.index (Shell.getArgsNoFlags (Shell.dropFlagArg [ "D", "define" ] cmd)) 0 == Just "install"
      && not (Array.all versionFixed (peclPkgs cmd))

  peclPkgs cmd =
    let xs = Shell.getArgsNoFlags (Shell.dropFlagArg [ "D", "define" ] cmd)
    in Array.dropWhile (_ == "install") (Array.dropWhile (_ /= "install") xs)

  versionFixed pkg
    | any (\s -> endsWith s pkg) [ ".tgz", ".tar", ".tar.gz", ".tar.bz2", ".zip", ".xml" ] = true
    | startsWith "http://" pkg || startsWith "https://" pkg = true
    | otherwise = hasPinnedVersion (dropChannel pkg)

  dropChannel pkg =
    let
      noScheme = case String.indexOf (String.Pattern "://") pkg of
        Just idx -> CU.drop (idx + 3) pkg
        Nothing -> pkg
    in
      case String.lastIndexOf (String.Pattern "/") noScheme of
        Just idx -> CU.drop (idx + 1) noScheme
        Nothing -> pkg

  hasPinnedVersion pkg =
    case String.lastIndexOf (String.Pattern "-") pkg of
      Nothing -> false
      Just idx -> case CU.charAt (idx + 1) pkg of
        Just c -> isAsciiDigit c || c == '$'
        Nothing -> false

-- DL3069: Pin versions in composer
dl3069 :: Rule ParsedShell
dl3069 instrs = dl3069Base instrs <> onbuild dl3069Base instrs

dl3069Base :: Rule ParsedShell
dl3069Base = simpleRule "DL3069" DLWarningC
  "Pin versions in composer. Instead of `composer require <vendor>/<package>` use `composer require <vendor>/<package>:<version>`"
  check
  where
  subcommands = [ "require", "r", "update", "u", "upgrade" ]
  ignoreFlags = [ "d", "working-dir" ]

  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotPin) args
    _ -> true

  forgotPin cmd =
    Shell.cmdHasArgs "composer" subcommands cmd
      && installIsFirst cmd
      && not (Array.all versionFixed (composerPkgs cmd))

  installIsFirst cmd =
    let xs = Array.dropWhile (_ == "global") (Shell.getArgsNoFlags (Shell.dropFlagArg ignoreFlags cmd))
    in case Array.index xs 0 of
      Just sub -> elem sub subcommands
      Nothing -> false

  composerPkgs cmd =
    attachLoose (Shell.getArgsNoFlags (Shell.dropFlagArg ignoreFlags cmd)) 0 []

  attachLoose xs i acc =
    case Array.index xs i of
      Nothing -> acc
      Just p ->
        if isPkg p then
          case Array.index xs (i + 1) of
            Just v | not (isPkg v) && not (hasConstraint p) ->
              attachLoose xs (i + 2) (Array.snoc acc (p <> ":" <> v))
            _ -> attachLoose xs (i + 1) (Array.snoc acc p)
        else
          attachLoose xs (i + 1) acc

  isPkg t = String.contains (String.Pattern "/") t
  hasConstraint t = Array.any isSep (CU.toCharArray t)
  isSep c = c == ':' || c == '=' || c == ' '

  versionFixed pkg =
    let cs = CU.toCharArray pkg
    in case Array.findIndex isSep cs of
      Nothing -> false
      Just idx ->
        let constraint = CU.drop (idx + 1) pkg
        in CU.length constraint > 0 && constraint /= "*"

-- DL3070: Pin versions in pie
dl3070 :: Rule ParsedShell
dl3070 instrs = dl3070Base instrs <> onbuild dl3070Base instrs

dl3070Base :: Rule ParsedShell
dl3070Base = simpleRule "DL3070" DLWarningC
  "Pin versions in pie. Instead of `pie install <vendor>/<package>` use `pie install <vendor>/<package>:<version>`"
  check
  where
  subcommands = [ "install", "build", "download" ]
  ignoreFlags =
    [ "with-php-config", "with-php-path", "with-phpize-path", "with-libdir"
    , "select", "make-parallel-jobs", "j", "working-dir", "d", "suppress-download-url-method"
    ]

  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotPin) args
    _ -> true

  forgotPin cmd =
    Shell.cmdHasArgs "pie" subcommands cmd
      && (case Array.index (Shell.getArgsNoFlags (Shell.dropFlagArg ignoreFlags cmd)) 0 of
            Just sub -> elem sub subcommands
            Nothing -> false)
      && not (Array.all versionFixed (piePkgs cmd))

  piePkgs cmd =
    Array.filter (\a -> notElem a subcommands) (Shell.getArgsNoFlags (Shell.dropFlagArg ignoreFlags cmd))

  versionFixed pkg
    | String.contains (String.Pattern "$") pkg = true
    | otherwise = case String.indexOf (String.Pattern ":") pkg of
        Nothing -> false
        Just idx -> CU.length (CU.drop (idx + 1) pkg) > 0
