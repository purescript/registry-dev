module Registry.App.CLI.Purs where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Array as Array
import Data.Codec as Codec
import Data.Codec.JSON as CJ
import Data.Codec.JSON.Common as CJ.Common
import Data.Codec.JSON.Record as CJ.Record
import Data.Foldable (foldMap)
import Data.String as String
import Iris.Effect (class Has)
import Iris.Effect.Eff (Eff)
import Node.ChildProcess.Types (Exit(..))
import Node.Library.Execa as Execa
import Registry.App.CLI.Process as Process
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.Version as Version

-- | The minimum compiler version that supports 'purs graph'
minPursGraph :: Version
minPursGraph = unsafeFromRight (Version.parse "0.14.0")

minPursuitPublish :: Version
minPursuitPublish = unsafeFromRight (Version.parse "0.14.7")

minLanguageCSTParser :: Version
minLanguageCSTParser = unsafeFromRight (Version.parse "0.15.0")

-- | Call a specific version of the PureScript compiler
callCompiler_ :: { version :: Maybe Version, command :: PursCommand, cwd :: Maybe FilePath } -> Aff Unit
callCompiler_ = void <<< callCompiler

data CompilerFailure
  = CompilationError (Array CompilerError)
  | UnknownError String
  | MissingCompiler

derive instance Eq CompilerFailure
derive instance Ord CompilerFailure

compilerFailureCodec :: CJ.Codec CompilerFailure
compilerFailureCodec = Codec.codec' decode encode
  where
  decode :: JSON -> Except CJ.DecodeError CompilerFailure
  decode json = except do
    map CompilationError (CJ.decode (CJ.array compilerErrorCodec) json)
      <|> map UnknownError (CJ.decode CJ.string json)
      <|> map (const MissingCompiler) (CJ.decode CJ.null json)

  encode :: CompilerFailure -> JSON
  encode = case _ of
    CompilationError errors -> CJ.encode (CJ.array compilerErrorCodec) errors
    UnknownError message -> CJ.encode CJ.string message
    MissingCompiler -> CJ.encode CJ.null unit

type CompilerError =
  { position :: SourcePosition
  , message :: String
  , errorCode :: String
  , errorLink :: String
  , filename :: FilePath
  , moduleName :: Maybe String
  }

compilerErrorCodec :: CJ.Codec CompilerError
compilerErrorCodec = CJ.named "CompilerError" $ CJ.Record.object
  { position: sourcePositionCodec
  , message: CJ.string
  , errorCode: CJ.string
  , errorLink: CJ.string
  , filename: CJ.string
  , moduleName: CJ.Common.nullable CJ.string
  }

type SourcePosition =
  { startLine :: Int
  , startColumn :: Int
  , endLine :: Int
  , endColumn :: Int
  }

sourcePositionCodec :: CJ.Codec SourcePosition
sourcePositionCodec = CJ.named "SourcePosition" $ CJ.Record.object
  { startLine: CJ.int
  , startColumn: CJ.int
  , endLine: CJ.int
  , endColumn: CJ.int
  }

-- TODO: This would be better handled with dodo-printer.
printCompilerErrors :: Array CompilerError -> String
printCompilerErrors errors = do
  let
    total = Array.length errors
    printed =
      errors # Array.mapWithIndex \n error -> String.joinWith "\n"
        [ "Error " <> show (n + 1) <> " of " <> show total
        , ""
        , printCompilerError error
        , ""
        ]

  String.joinWith "\n" printed
  where
  printCompilerError :: CompilerError -> String
  printCompilerError { moduleName, filename, message, errorLink, position } =
    String.joinWith "\n"
      [ foldMap (\name -> "  Module: " <> name <> "\n") moduleName <> "  File: " <> filename <> "\n"
      , "  Message:"
      , ""
      , message
      -- The message has a newline, so no need for another.
      , "  Position:"
      , "  " <> show position.startLine <> ":" <> show position.startColumn <> " - " <> show position.endLine <> ":" <> show position.endColumn
      , ""
      , "  Error details:"
      , "  " <> errorLink
      ]

type CompilerArgs =
  { version :: Maybe Version
  , cwd :: Maybe FilePath
  , command :: PursCommand
  }

data CompileProfile = PackageBuild | PackageSetBuild

data PursCommand
  = Version
  | Compile { globs :: Array FilePath, profile :: CompileProfile }
  | Publish { resolutions :: FilePath }
  | Graph { globs :: Array FilePath }

printCommand :: PursCommand -> Array String
printCommand = case _ of
  Version -> [ "--version" ]
  Compile { globs } -> [ "compile" ] <> globs <> [ "--json-errors" ]
  Publish { resolutions } -> [ "publish", "--manifest", "purs.json", "--resolutions", resolutions ]
  Graph { globs } -> [ "graph" ] <> globs <> [ "--json-errors" ]

-- | Call a specific version of the PureScript compiler
callCompiler :: CompilerArgs -> Aff (Either CompilerFailure String)
callCompiler compilerArgs = do
  let
    -- If no version is provided, uses 'purs'. Otherwise, converts a string version 'v0.13.0' or
    -- '0.13.0' to the standard format for executables, ie. 'purs-0_13_0'.
    purs =
      case compilerArgs.version of
        Nothing -> "purs"
        Just version ->
          append "purs-"
            $ String.replaceAll (String.Pattern ".") (String.Replacement "_")
            $ Version.print version

    errorsCodec = CJ.named "CompilerErrors" $ CJ.Record.object
      { errors: CJ.array compilerErrorCodec
      }

    -- Keep normal parallel compilation for individual packages. Whole package
    -- sets need serial compilation and compacting GC to fit the server.
    profileArgs = case compilerArgs.command of
      Compile { profile: PackageSetBuild } -> [ "-N1", "-c" ]
      _ -> []

    -- Bound the compiler heap, not the registry process, with room for swap.
    args = printCommand compilerArgs.command <> [ "+RTS", "-M3G" ] <> profileArgs <> [ "-RTS" ]

  result <- Process.run $ Execa.execa purs args (_ { cwd = compilerArgs.cwd })
  pure case result.exit of
    Normally 0 ->
      Right result.stdout
    _
      | result.originalMessage == Just (String.joinWith " " [ "spawn", purs, "ENOENT" ]) -> Left MissingCompiler
      | otherwise -> Left do
          let
            output = case compilerArgs.version of
              Nothing -> result.stdout
              Just version | Right min <- Version.parse "0.14.0", version < min -> result.stderr
              Just _ -> result.stdout
          case parseJson errorsCodec output of
            Left err -> UnknownError $ String.joinWith "\n" [ result.stdout, result.stderr, CJ.DecodeError.print err ]
            Right ({ errors } :: { errors :: Array CompilerError })
              | Array.null errors -> UnknownError "Non-normal exit code, but no errors reported."
              | otherwise -> CompilationError errors

-- | The error message pattern indicating a race condition in the PureScript
-- | compiler's parallel compilation. This is a transient error that can be
-- | resolved by retrying.
compilerRaceConditionError :: String
compilerRaceConditionError = "Unexpected end of JSON input"

-- | We keep heap exhaustion classified as an unknown error rather than expanding
-- | CompilerFailure because only niche recovery paths need to distinguish it.
isCompilerHeapExhaustion :: CompilerFailure -> Boolean
isCompilerHeapExhaustion = case _ of
  UnknownError err -> String.contains (String.Pattern "purs: Heap exhausted") err
  _ -> false

-- | Check if a compiler failure is due to the known race condition bug.
isCompilerRaceCondition :: CompilerFailure -> Boolean
isCompilerRaceCondition failure = case failure of
  UnknownError err -> not (isCompilerHeapExhaustion failure) && String.contains (String.Pattern compilerRaceConditionError) err
  _ -> false

-- | Compile PureScript source files with automatic retry for transient errors.
-- | Uses bounded retries when the "Unexpected end of JSON input" race condition occurs.
-- | Package builds that exhaust the heap get one serial, compacting attempt with
-- | the same heap limit, using the profile already used for whole package sets.
compile
  :: forall s
   . Has Log s
  => { globs :: Array FilePath, profile :: CompileProfile, version :: Maybe Version, cwd :: Maybe FilePath }
  -> Eff s String (Either CompilerFailure String)
compile { globs, profile, version, cwd } = go 1
  where
  maxRetries = 3

  go :: Int -> Eff s String (Either CompilerFailure String)
  go attempt = do
    result <- Iris.fromAff $ callCompiler { command: Compile { globs, profile }, version, cwd }
    case result of
      Left err | isCompilerHeapExhaustion err -> case profile of
        PackageBuild -> do
          Log.warn "Compiler heap exhausted; retrying once with serial compilation and compacting GC at the same heap limit."
          Iris.fromAff $ callCompiler { command: Compile { globs, profile: PackageSetBuild }, version, cwd }
        PackageSetBuild -> pure result
      Left err | isCompilerRaceCondition err && attempt < maxRetries -> do
        Log.warn $ "Compiler race condition detected (attempt " <> show attempt <> "/" <> show maxRetries <> "), retrying..."
        go (attempt + 1)
      _ -> pure result
