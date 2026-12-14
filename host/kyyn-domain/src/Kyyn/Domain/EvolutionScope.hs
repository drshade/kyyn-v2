{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Domain.EvolutionScope
  ( Claim, ScopeReport(..), SourceEffect(..), scopeProblems, reviewScope, effectClaim, subjectOf, classify ) where

import Data.Foldable (toList)
import Data.List (intercalate, nub, stripPrefix, isSuffixOf)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Path (RelativePath, relativeName)
import Kyyn.Domain.Root (pluginPackagesLocation)
import Kyyn.Domain.View (isViewPath)
import Kyyn.Domain.StoragePath (encodeComponent, decodeComponent)
import Kyyn.Types.Evolution (Declaration(..), Subject(..))

type Claim = Declaration RelativePath

-- Keep every position, including the projection and data-only edits.
data ScopeReport = ScopeReport [[Claim]] [SourceEffect] deriving (Eq, Show)
data SourceEffect = SourceEffect Claim (NonEmpty RelativePath) | PackageEffect Claim
  deriving (Eq, Show)

effectClaim :: SourceEffect -> Claim
effectClaim (SourceEffect claim _) = claim
effectClaim (PackageEffect claim) = claim

subjectOf :: Declaration path -> Subject path
subjectOf (Add subject) = subject
subjectOf (Modify subject) = subject
subjectOf (Remove subject) = subject

-- Matching is deliberately separate from observation. Invalid scope still
-- has a complete report for review, including unmatched declarations.
scopeProblems :: ScopeReport -> [Diagnostic]
scopeProblems = concat . Map.elems . problemsBySubject

-- A conflicting or duplicated claim cannot verify an observation, even
-- when one of the declarations happens to have the right operation.
reviewScope :: ScopeReport -> ([([SourceEffect], [Claim])], [SourceEffect])
reviewScope scope@(ScopeReport steps effects) = (map review steps, filter invalid effects)
  where
    problems = problemsBySubject scope
    invalid effect = Map.member (subjectOf (effectClaim effect)) problems
    verified = Map.fromList [(effectClaim e,e) | e <- effects, not (invalid e)]
    review claims = ([e | c <- claims, Just e <- [Map.lookup c verified]],
                     filter (\c -> Map.notMember c verified) claims)

problemsBySubject :: ScopeReport -> Map.Map (Subject RelativePath) [Diagnostic]
problemsBySubject (ScopeReport steps effects) = Map.filter (not . null) (Map.mapWithKey inspect grouped)
  where
    grouped = Map.fromListWith (++)
      ([(subjectOf claim, [Left (position,claim)]) | (position,claims) <- zip [1 :: Int ..] steps, claim <- claims] ++
       [(subjectOf (effectClaim effect), [Right effect]) | effect <- effects])
    inspect subject entries =
      let claims = reverse [entry | Left entry <- entries]
          actual = [effect | Right effect <- entries]
          positions = map fst claims
          paths = [relativeName p | SourceEffect _ ps <- actual, p <- toList ps]
          context = show (fmap relativeName subject) ++ " at " ++ intercalate ", " (if null paths then [expectedPath subject] else paths)
          issue detail = errorDiagnostic "evolution.scope" (context ++ ": " ++ detail)
          location = " at steps " ++ intercalate ", " (map show (nub positions))
          repeated = [issue ("duplicate declaration at step " ++ show position) |
            position <- nub positions, length (filter (== position) positions) > 1]
          exclusive = [issue ("exclusive subject claimed" ++ location) |
            not (shareable subject), length (nub positions) > 1]
          conflicts = [issue ("conflicting operations" ++ location) | length (nub (map snd claims)) > 1]
          mismatch = case actual of
            [] -> [issue ("stale declaration" ++ location)]
            [effect] ->
              let observed = effectClaim effect
              in [issue ("unclaimed " ++ show (fmap relativeName observed)) | null claims] ++
                 [issue ("step " ++ show position ++ " claims " ++ show (fmap relativeName claim) ++ ", observed " ++ show (fmap relativeName observed)) |
                   (position,claim) <- claims, claim /= observed]
            _ -> [issue "multiple observations of one subject"]
      in mismatch ++ repeated ++ exclusive ++ conflicts

shareable :: Subject path -> Bool
shareable (Module _) = True
shareable (Page _) = True
shareable (SupportingFile _) = True
shareable _ = False

-- No observed paths exist for a stale claim. Identify the owning location.
expectedPath :: Subject RelativePath -> FilePath
expectedPath subject = case subject of
  Module name -> "src/" ++ map (\c -> if c == '.' then '/' else c) (Text.unpack name) ++ ".{hs,lhs}"
  Page path -> relativeName path
  SupportingFile path -> relativeName path
  Example name -> "examples/" ++ encodeComponent name ++ "/"
  PluginPackage name -> "plugins/packages/" ++ Text.unpack name ++ "/"
  PluginConfiguration name -> "plugins/config/" ++ Text.unpack name ++ ".dhall"
  BuildDefinition -> "flake.nix"
  DependencyLock -> "flake.lock"
  _ -> "kb.dhall"

-- Package paths are compared once by pluginChanges.
classify :: RelativePath -> Maybe (Subject RelativePath)
classify path
  | Just rest <- stripPrefix (relativeName pluginPackagesLocation ++ "/") name
  , '/' `elem` rest = Nothing
  | otherwise = Just subject
  where
    name = relativeName path
    subject
      | name == "kb.dhall" = DefinitionSource
      | name == "flake.nix" = BuildDefinition
      | name == "flake.lock" = DependencyLock
      | isViewPath path = Page path
      | Just source <- stripPrefix "src/" name
      , let ext = if ".lhs" `isSuffixOf` source then ".lhs" else ".hs"
      , Just stem <- Text.stripSuffix ext (Text.pack source) = Module (Text.replace "/" "." stem)
      | Just rest <- stripPrefix "examples/" name, (directory,'/':_) <- break (== '/') rest
      , Right logical <- decodeComponent directory = Example logical
      | Just file <- stripPrefix "plugins/config/" name, '/' `notElem` file
      , Just plugin <- Text.stripSuffix ".dhall" (Text.pack file) = PluginConfiguration plugin
      | otherwise = SupportingFile path
