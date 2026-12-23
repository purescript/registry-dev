module Registry.Scripts.BenchBackends where

import Registry.App.Prelude

import Data.Array as Array
import Data.Map as Map
import Data.String as String
import Effect.Console as Console
import Effect.Exception as Exception
import Registry.Foreign.Stdin as Stdin
import Registry.PackageName as PackageName
import Registry.Range as Range
import Registry.Scripts.BenchSolver as Bench
import Registry.Solver as Solver
import Registry.Version as Version

main :: Effect Unit
main = do
  input <- Stdin.readText
  real <- either Exception.throw pure (fromIndex input)
  for_ (real <> Bench.syntheticWorkloads) measure

-- The driver projects JSON Lines to tab-separated fields before timing.
-- Package names, versions and ranges cannot contain tabs or colons.
fromIndex :: String -> Either String (Array Bench.Workload)
fromIndex "" = Right []
fromIndex input = do
  entries <- traverse parseEntry (String.split (String.Pattern "\n") input)
  let index = Array.foldl (\acc (Tuple name versions) -> Map.insertWith Map.union name versions acc) Map.empty entries
  for [ "aff", "halogen", "spec", "tidy" ] \name -> do
    pkg <- PackageName.parse name
    latest <- note ("Snapshot missing " <> name) $ Map.lookup pkg index >>= Map.findMax
    pure $ Bench.workload (name <> "@" <> Version.print latest.key) index latest.value (Bench.Solvable Nothing)
  where
  parseEntry line = do
    let fields = String.split (String.Pattern "\t") line
    name <- note "Missing package" (Array.index fields 0) >>= PackageName.parse
    version <- note "Missing version" (Array.index fields 1) >>= Version.parse
    deps <- traverse parseDep (Array.drop 2 fields)
    pure $ Tuple name (Map.singleton version (Map.fromFoldable deps))

  parseDep field = case String.split (String.Pattern ":") field of
    [ name, range ] -> Tuple <$> PackageName.parse name <*> Range.parse range
    _ -> Left $ "Invalid dependency: " <> field

measure :: Bench.Workload -> Effect Unit
measure work = do
  let expected = work.run unit
  either Exception.throw pure (Bench.validate work expected)
  Console.log $ work.label <> "=" <> render expected
  let check result = unless (result == expected) $ Exception.throw (work.label <> ": inconsistent result")
  for_ (Array.range 1 10) \_ -> check (work.run unit)
  for_ (Array.range 1 40) \_ -> do
    Console.time work.label
    let result = work.run unit
    Console.timeEnd work.label
    check result

render :: Bench.Outcome -> String
render = case _ of
  Left errors -> show $ map Solver.printSolverError $ Array.fromFoldable errors
  Right { resolutions } -> String.joinWith "," $ map
    (\(Tuple name version) -> PackageName.print name <> "@" <> Version.print version)
    (Map.toUnfoldable resolutions)
