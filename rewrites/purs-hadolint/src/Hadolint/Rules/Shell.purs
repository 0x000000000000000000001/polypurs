module Hadolint.Rules.Shell
  ( dl3001
  , dl3003
  , dl3004
  , dl3027
  , dl3046
  , dl3047
  , dl3059
  , dl4001
  , dl4005
  , dl4006
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, elem)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits as CU
import Hadolint.Ast (BaseImage(..), Image(..), Instruction(..), RunFlags)
import Hadolint.Pragma (parseShellPragma)
import Hadolint.Rule (DLSeverity(..), Rule, customRule, foldArguments, onbuild, simpleRule, startsWith)
import Hadolint.Shell (ParsedShell)
import Hadolint.Shell as Shell

-- DL3001: Senseless bash commands in Docker container
dl3001 :: Rule ParsedShell
dl3001 instrs = dl3001Base instrs <> onbuild dl3001Base instrs

dl3001Base :: Rule ParsedShell
dl3001Base = simpleRule "DL3001" DLInfoC
  "For some bash commands it makes no sense running them in a Docker container like `ssh`, `vim`, `shutdown`, `service`, `ps`, `free`, `top`, `kill`, `mount`, `ifconfig`"
  check
  where
  check = case _ of
    Run args _ -> foldArguments hasNoInvalid args
    _ -> true
  hasNoInvalid ps = not (Array.any (\n -> Set.member n invalidCmds) (Shell.findCommandNames ps))
  invalidCmds = Set.fromFoldable
    [ "free", "kill", "mount", "ps", "service", "shutdown", "ssh", "top", "vim" ]

-- DL3003: Use WORKDIR to switch to a directory
dl3003 :: Rule ParsedShell
dl3003 = simpleRule "DL3003" DLWarningC "Use WORKDIR to switch to a directory" check
  where
  check = case _ of
    Run args _ -> foldArguments (not <<< Shell.usingProgram "cd") args
    _ -> true

-- DL3004: Do not use sudo
dl3004 :: Rule ParsedShell
dl3004 instrs = dl3004Base instrs <> onbuild dl3004Base instrs

dl3004Base :: Rule ParsedShell
dl3004Base = simpleRule "DL3004" DLErrorC
  "Do not use sudo as it leads to unpredictable behavior. Use a tool like gosu to enforce root"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (not <<< Shell.usingProgram "sudo") args
    _ -> true

-- DL3027: Do not use apt
dl3027 :: Rule ParsedShell
dl3027 instrs = dl3027Base instrs <> onbuild dl3027Base instrs

dl3027Base :: Rule ParsedShell
dl3027Base = simpleRule "DL3027" DLWarningC
  "Do not use apt as it is meant to be an end-user tool, use apt-get or apt-cache instead"
  check
  where
  check = case _ of
    Run args _ -> foldArguments (not <<< Shell.usingProgram "apt") args
    _ -> true

-- DL3046: useradd without -l and high UID
dl3046 :: Rule ParsedShell
dl3046 instrs = dl3046Base instrs <> onbuild dl3046Base instrs

dl3046Base :: Rule ParsedShell
dl3046Base = simpleRule "DL3046" DLWarningC
  "`useradd` without flag `-l` and high UID will result in excessively large Image."
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotFlagL) args
    _ -> true
  forgotFlagL cmd =
    cmd.name == "useradd"
      && not (Shell.hasAnyFlag [ "l", "no-log-init" ] cmd)
      && Shell.hasAnyFlag [ "u", "uid" ] cmd
      && Array.any (\uid -> CU.length uid > 5) (Shell.getFlagArg "u" cmd)

-- DL3047: Avoid use of wget without progress bar
dl3047 :: Rule ParsedShell
dl3047 instrs = dl3047Base instrs <> onbuild dl3047Base instrs

dl3047Base :: Rule ParsedShell
dl3047Base = simpleRule "DL3047" DLInfoC
  "Avoid use of wget without progress bar. Use `wget --progress=dot:giga <url>`. Or consider using `-q` or `-nv` (shorthands for `--quiet` or `--no-verbose`)."
  check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands forgotProgress) args
    _ -> true
  forgotProgress cmd =
    cmd.name == "wget"
      && not (Shell.hasFlag "progress" cmd)
      && not (hasSpecialFlags cmd)
  hasSpecialFlags cmd =
    Shell.hasAnyFlag [ "q", "quiet" ] cmd
      || Shell.hasAnyFlag [ "o", "output-file" ] cmd
      || Shell.hasAnyFlag [ "a", "append-output" ] cmd
      || Shell.hasAnyFlag [ "no-verbose" ] cmd
      || Shell.cmdHasArgs "wget" [ "-nv" ] cmd

-- DL3059: Multiple consecutive `RUN` instructions. Consider consolidation.
data Dl3059Acc
  = Dl3059Empty
  | Dl3059Acc { flags :: RunFlags, count :: Int }

dl3059 :: Rule ParsedShell
dl3059 = customRule step Dl3059Empty
  where
  code = "DL3059"
  severity = DLInfoC
  message = "Multiple consecutive `RUN` instructions. Consider consolidation."

  step line st = case _ of
    Run args fl ->
      let cnt = foldArguments (\ps -> Array.length ps.presentCommands) args
      in case st.state of
        Dl3059Empty -> st { state = Dl3059Acc { flags: fl, count: cnt } }
        Dl3059Acc prev ->
          if prev.flags /= fl || cnt > 1 || prev.count > 1 then
            st { state = Dl3059Acc { flags: fl, count: cnt } }
          else
            st { failures = Array.snoc st.failures { code, severity, message, line } }
    Comment _ -> st
    _ -> st { state = Dl3059Empty }

-- DL4001: Either use Wget or Curl but not both
dl4001 :: Rule ParsedShell
dl4001 instrs = dl4001Base instrs <> onbuild dl4001Base instrs

dl4001Base :: Rule ParsedShell
dl4001Base = customRule step Set.empty
  where
  code = "DL4001"
  severity = DLWarningC
  message = "Either use Wget or Curl but not both"

  step line st = case _ of
    From _ -> st { state = Set.empty }
    Run args _ ->
      let
        newArgs = foldArguments extractCurlWget args
        newState = Set.union st.state newArgs
        st' = st { state = newState }
      in
        if not (Set.isEmpty newArgs) && Set.size newState >= 2 then
          st' { failures = Array.snoc st'.failures { code, severity, message, line } }
        else
          st'
    _ -> st

  extractCurlWget ps =
    Set.fromFoldable
      ( Array.mapMaybe
          ( \w ->
              if w == "curl" then Just 0
              else if w == "wget" then Just 1
              else Nothing
          )
          (Shell.findCommandNames ps)
      )

-- DL4005: Use SHELL to change the default shell
dl4005 :: Rule ParsedShell
dl4005 instrs = dl4005Base instrs <> onbuild dl4005Base instrs

dl4005Base :: Rule ParsedShell
dl4005Base = simpleRule "DL4005" DLWarningC "Use SHELL to change the default shell" check
  where
  check = case _ of
    Run args _ -> foldArguments (Shell.noCommands (Shell.cmdHasArgs "ln" [ "/bin/sh" ])) args
    _ -> true

-- DL4006: Set the SHELL option -o pipefail before RUN with a pipe in it
type ShellInfo = { nonPosix :: Boolean, pipefail :: Boolean }

type Dl4006Acc =
  { inStage :: Boolean
  , current :: Maybe String
  , shell :: ShellInfo
  , defaultShell :: ShellInfo
  , stages :: Map.Map String ShellInfo
  }

dl4006 :: Rule ParsedShell
dl4006 = customRule step initAcc
  where
  code = "DL4006"
  severity = DLWarningC
  message = "Set the SHELL option -o pipefail before RUN with a pipe in it. If you are using /bin/sh in an alpine image or if your shell is symlinked to busybox then consider explicitly setting your SHELL to /bin/ash, or disable this check"

  posixShell = { nonPosix: false, pipefail: false }
  initAcc =
    { inStage: false
    , current: Nothing
    , shell: posixShell
    , defaultShell: posixShell
    , stages: Map.empty
    }

  step line st = case _ of
    From (BaseImage { image, alias }) -> st { state = enterStage image alias st.state }
    Comment com -> case parseShellPragma com of
      Just sh -> st { state = applyShellPragma (isNonPosixShell sh) st.state }
      Nothing -> st
    Shell args ->
      let
        info =
          { nonPosix: foldArguments (isNonPosixShell <<< _.original) args
          , pipefail: foldArguments hasPipefailOption args
          }
      in
        st { state = setShell info st.state }
    Run args _ ->
      if st.state.shell.nonPosix || st.state.shell.pipefail then
        st
      else if foldArguments Shell.hasPipes args && not (foldArguments Shell.heredocSetsPipefail args) then
        st { failures = Array.snoc st.failures { code, severity, message, line } }
      else
        st
    _ -> st

  enterStage (Image { registryName, imageName }) als acc =
    let
      inherited = case registryName of
        Nothing -> fromMaybe acc.defaultShell (Map.lookup imageName acc.stages)
        Just _ -> acc.defaultShell
    in
      setShell inherited (acc { inStage = true, current = als })

  setShell info acc =
    acc
      { shell = info
      , stages = case acc.current of
          Just name -> Map.insert name info acc.stages
          Nothing -> acc.stages
      }

  applyShellPragma nonPosix acc =
    if acc.inStage then setShell (acc.shell { nonPosix = nonPosix }) acc
    else acc { shell = acc.shell { nonPosix = nonPosix }, defaultShell = acc.defaultShell { nonPosix = nonPosix } }

  isNonPosixShell name = any (\np -> startsWith np name) Shell.nonPosixShells

  hasPipefailOption ps =
    Array.any
      ( \cmd ->
          elem (Shell.shellBasename cmd.name) [ "bash", "zsh", "ash" ]
            && Shell.hasFlag "o" cmd
            && Array.any (\p -> p.arg == "pipefail") cmd.arguments
      )
      ps.presentCommands
