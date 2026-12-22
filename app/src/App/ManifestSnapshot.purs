module Registry.App.ManifestSnapshot (ManifestSnapshot, fromIndex, index, dependants, compilerIndex) where

import Registry.App.Prelude

import Data.Array as Array
import Data.Lazy (Lazy)
import Data.Lazy as Lazy
import Data.List as List
import Data.Map as Map
import Effect.Ref as Ref
import Registry.ManifestIndex as ManifestIndex
import Registry.Range as Range
import Registry.Solver as Solver

-- Keep the derived order with its immutable index. Ordinary manifest reads
-- never force the sort, and metadata-only changes reuse it across jobs.
data ManifestSnapshot = ManifestSnapshot
  { manifests :: ManifestIndex
  , byName :: Lazy (Map PackageName (List (Tuple Range Manifest)))
  , previous :: Ref (Maybe { compilers :: NonEmptyArray Version, metadata :: Map PackageName Metadata, result :: Solver.CompilerIndex })
  }

fromIndex :: ManifestIndex -> Effect ManifestSnapshot
fromIndex manifests = do
  previous <- Ref.new Nothing
  let byName = Lazy.defer \_ -> Array.foldr addManifest Map.empty (ManifestIndex.toSortedArray ManifestIndex.ConsiderRanges manifests)
  pure $ ManifestSnapshot { manifests, byName, previous }
  where
  -- Prepending in reverse order preserves the order in which jobs are queued.
  addManifest manifest@(Manifest { dependencies }) acc =
    foldlWithIndex addDependency acc dependencies
    where
    addDependency name byName range = Map.alter prepend name byName
      where
      prepend entries = Just $ List.Cons (Tuple range manifest) (fromMaybe List.Nil entries)

index :: ManifestSnapshot -> ManifestIndex
index (ManifestSnapshot snapshot) = snapshot.manifests

dependants :: ManifestSnapshot -> PackageName -> Version -> List Manifest
dependants (ManifestSnapshot { byName }) name version = do
  let entries = fromMaybe List.Nil $ Map.lookup name (Lazy.force byName)
  entries # List.mapMaybe \(Tuple range manifest) -> if Range.includes range version then Just manifest else Nothing

-- A pull can change more than the version that just compiled. Compare the
-- solver inputs for every version rather than assuming a single local write.
compilerIndex :: ManifestSnapshot -> NonEmptyArray Version -> Map PackageName Metadata -> Effect (Either PackageName Solver.CompilerIndex)
compilerIndex (ManifestSnapshot { manifests, previous }) compilers metadata = do
  cached <- Ref.read previous
  let
    seed = case cached of
      Just old | old.compilers == compilers -> old
      _ -> { compilers, metadata: Map.empty, result: Solver.buildCompilerIndex compilers ManifestIndex.empty Map.empty }
    updatePackage name acc versions = do
      current <- acc
      meta <- note name (Map.lookup name metadata)
      let
        old = Map.lookup name seed.metadata
        supported version (Metadata m) = _.compilers <$> Map.lookup version m.published
        update version result manifest
          | Just (supported version meta) == map (supported version) old = result
          | otherwise = Solver.updateCompilerIndex result manifest meta
      pure $ foldlWithIndex update current versions
  case foldlWithIndex updatePackage (Right seed.result) (ManifestIndex.toMap manifests) of
    Left missing -> pure $ Left missing
    Right result -> do
      Ref.write (Just { compilers, metadata, result }) previous
      pure $ Right result
