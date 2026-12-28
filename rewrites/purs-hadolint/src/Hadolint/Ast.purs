module Hadolint.Ast
  ( LineNumber
  , Image(..)
  , BaseImage(..)
  , Arguments(..)
  , RunMount(..)
  , RunFlags(..)
  , defaultRunFlags
  , CopyFlags(..)
  , defaultCopyFlags
  , AddFlags(..)
  , defaultAddFlags
  , PortSpec(..)
  , CheckArgs(..)
  , Healthcheck(..)
  , Pragma(..)
  , Instruction(..)
  , InstructionPos(..)
  , Dockerfile
  , parseImageRef
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple)

type LineNumber = Int

newtype Image = Image
  { registryName :: Maybe String
  , imageName :: String
  }

derive instance eqImage :: Eq Image
derive instance ordImage :: Ord Image

instance showImage :: Show Image where
  show (Image { registryName, imageName }) = case registryName of
    Just r -> r <> "/" <> imageName
    Nothing -> imageName

newtype BaseImage = BaseImage
  { image :: Image
  , tag :: Maybe String
  , digest :: Maybe String
  , alias :: Maybe String
  , platform :: Maybe String
  }

derive instance eqBaseImage :: Eq BaseImage
derive instance ordBaseImage :: Ord BaseImage

data Arguments a
  = ArgumentsText a
  | ArgumentsList a

derive instance eqArguments :: Eq a => Eq (Arguments a)
derive instance ordArguments :: Ord a => Ord (Arguments a)
derive instance functorArguments :: Functor Arguments

data RunMount
  = CacheMount
      { target :: String
      , from :: Maybe String
      , source :: Maybe String
      , id :: Maybe String
      , sharing :: Maybe String
      }
  | BindMount
      { target :: String
      , from :: Maybe String
      , source :: Maybe String
      }
  | TmpfsMount
      { target :: String
      }
  | SecretMount
      { id :: Maybe String
      , target :: Maybe String
      }
  | SshMount
      { id :: Maybe String
      }

derive instance eqRunMount :: Eq RunMount
derive instance ordRunMount :: Ord RunMount

newtype RunFlags = RunFlags
  { mounts :: Array RunMount
  , network :: Maybe String
  , security :: Maybe String
  }

derive instance eqRunFlags :: Eq RunFlags
derive instance ordRunFlags :: Ord RunFlags

defaultRunFlags :: RunFlags
defaultRunFlags = RunFlags
  { mounts: []
  , network: Nothing
  , security: Nothing
  }

newtype CopyFlags = CopyFlags
  { chown :: Maybe String
  , chmod :: Maybe String
  , link :: Boolean
  , from :: Maybe String
  , parents :: Boolean
  , exclude :: Array String
  }

derive instance eqCopyFlags :: Eq CopyFlags
derive instance ordCopyFlags :: Ord CopyFlags

defaultCopyFlags :: CopyFlags
defaultCopyFlags = CopyFlags
  { chown: Nothing
  , chmod: Nothing
  , link: false
  , from: Nothing
  , parents: false
  , exclude: []
  }

newtype AddFlags = AddFlags
  { chown :: Maybe String
  , chmod :: Maybe String
  , link :: Boolean
  , keepGitDir :: Boolean
  , checksum :: Maybe String
  }

derive instance eqAddFlags :: Eq AddFlags
derive instance ordAddFlags :: Ord AddFlags

defaultAddFlags :: AddFlags
defaultAddFlags = AddFlags
  { chown: Nothing
  , chmod: Nothing
  , link: false
  , keepGitDir: false
  , checksum: Nothing
  }

data PortSpec
  = PortSingle Int (Maybe String)
  | PortRange Int Int (Maybe String)
  | PortVar String

derive instance eqPortSpec :: Eq PortSpec
derive instance ordPortSpec :: Ord PortSpec

newtype CheckArgs a = CheckArgs
  { checkCommand :: Arguments a
  , interval :: Maybe String
  , timeout :: Maybe String
  , startPeriod :: Maybe String
  , startInterval :: Maybe String
  , retries :: Maybe Int
  }

derive instance eqCheckArgs :: Eq a => Eq (CheckArgs a)
derive instance functorCheckArgs :: Functor CheckArgs

data Healthcheck a
  = NoCheck
  | Check (CheckArgs a)

derive instance eqHealthcheck :: Eq a => Eq (Healthcheck a)
derive instance functorHealthcheck :: Functor Healthcheck

data Pragma
  = Escape Char
  | Syntax String

derive instance eqPragma :: Eq Pragma

data Instruction a
  = From BaseImage
  | Add { sources :: Array String, target :: String } AddFlags
  | User String
  | Label (Array (Tuple String String))
  | Stopsignal String
  | Copy { sources :: Array String, target :: String } CopyFlags
  | Run (Arguments a) RunFlags
  | Cmd (Arguments a)
  | Shell (Arguments a)
  | Workdir String
  | Expose (Array PortSpec)
  | Volume String
  | Entrypoint (Arguments a)
  | Maintainer String
  | Env (Array (Tuple String String))
  | Arg String (Maybe String)
  | Comment String
  | OnBuild (Instruction a)
  | Healthcheck (Healthcheck a)
  | Pragma Pragma

derive instance eqInstruction :: Eq a => Eq (Instruction a)
derive instance functorInstruction :: Functor Instruction

type InstructionPos a =
  { instruction :: Instruction a
  , lineNumber :: LineNumber
  }

type Dockerfile a = Array (InstructionPos a)

-- | Parse an image reference `[registry/]name[:tag][@digest]` into `Image`, tag, and digest.
-- | Matches `language-docker`'s registry detection (first path segment contains `.`, `:`, or is `localhost`).
parseImageRef :: String -> { image :: Image, tag :: Maybe String, digest :: Maybe String }
parseImageRef raw =
  let
    -- Split off @digest first
    digestSplit = case String.indexOf (String.Pattern "@") raw of
      Just idx ->
        { beforeDigest: CU.take idx raw
        , digest: Just (CU.drop (idx + 1) raw)
        }
      Nothing ->
        { beforeDigest: raw
        , digest: Nothing
        }
    -- Split registry vs remainder
    regSplit = case String.indexOf (String.Pattern "/") digestSplit.beforeDigest of
      Just slashIdx ->
        let
          firstSeg = CU.take slashIdx digestSplit.beforeDigest
          rest = CU.drop (slashIdx + 1) digestSplit.beforeDigest
          isReg =
            String.contains (String.Pattern ".") firstSeg
              || String.contains (String.Pattern ":") firstSeg
              || firstSeg == "localhost"
        in
          if isReg && CU.length rest > 0 then
            { registryName: Just firstSeg, nameAndTag: rest }
          else
            { registryName: Nothing, nameAndTag: digestSplit.beforeDigest }
      Nothing ->
        { registryName: Nothing, nameAndTag: digestSplit.beforeDigest }
    -- Split :tag from nameAndTag (must be after any slash, so take last ':' if not inside ${...})
    tagSplit = splitImageTag regSplit.nameAndTag
  in
    { image: Image { registryName: regSplit.registryName, imageName: tagSplit.name }
    , tag: tagSplit.tag
    , digest: digestSplit.digest
    }

splitImageTag :: String -> { name :: String, tag :: Maybe String }
splitImageTag s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    colonIdx = findTagColon cs len 0 0 Nothing
  in
    case colonIdx of
      Just idx ->
        let
          t = CU.drop (idx + 1) s
        in
          if CU.length t > 0 then
            { name: CU.take idx s, tag: Just t }
          else
            { name: s, tag: Nothing }
      Nothing ->
        { name: s, tag: Nothing }
  where
  findTagColon cs len i braceDepth lastColon
    | i >= len = lastColon
    | otherwise = case Array.index cs i of
        Just '{' -> findTagColon cs len (i + 1) (braceDepth + 1) lastColon
        Just '}' -> findTagColon cs len (i + 1) (max 0 (braceDepth - 1)) lastColon
        Just '/' -> findTagColon cs len (i + 1) braceDepth Nothing
        Just ':' ->
          if braceDepth == 0 then findTagColon cs len (i + 1) braceDepth (Just i)
          else findTagColon cs len (i + 1) braceDepth lastColon
        _ -> findTagColon cs len (i + 1) braceDepth lastColon
