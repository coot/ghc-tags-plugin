{-# LANGUAGE FlexibleInstances  #-}
{-# LANGUAGE NamedFieldPuns     #-}
{-# LANGUAGE StandaloneDeriving #-}

module Plugin.GhcTags.Options
  ( Options (..)
  , ParserResult (..)
  , Filter (..)
  , PatternMatches (..)
  , DerivedInstances (..)
  , runOptionParser
  ) where

import           Data.Bool (bool)
import           Data.Monoid (Last (..))
import           Data.Functor.Identity (Identity (..))
import           Options.Applicative

import           GhcTags.Ghc (Filter (..), PatternMatches (..), DerivedInstances (..))


etagsParser :: Parser Bool
etagsParser = switch $
       short 'e'
    <> long "etags"
    <> showDefault
    <> help "produce emacs etags file"

streamParser :: Parser Bool
streamParser = switch $
       short 's'
    <> long "stream"
    <> showDefault
    <> help ( "stream tags from the tags file when updating its contents"
           ++ " with the tags found in the current module" )

filePathParser :: Parser FilePath
filePathParser =
    strArgument $
         help "tags file relative to cabal.project or stack.yaml: default tags or TAGS (with --etags)"
      <> metavar "file_path"

debugParser :: Parser Bool
debugParser = switch $
       long "debug"
    <> showDefault
    <> help "report tag counts, file sizes, and update timings"

qualifiedParser :: Parser Bool
qualifiedParser = switch $
       short 'q'
    <> long "qualified"
    <> help "also generate names qualified by the defining module"

exportedOnlyParser :: Parser Bool
exportedOnlyParser = switch $
       short 'x'
    <> long "exported-only"
    <> help "only generate tags for exported declarations"

noLocalsParser :: Parser Bool
noLocalsParser = switch $
       short 'L'
    <> long "no-locals"
    <> help "exclude bindings nested inside declarations"

patternMatchesParser :: Parser PatternMatches
patternMatchesParser =
        bool ExcludePatternMatches IncludePatternMatches
    <$> switch (
             short 'p'
          <> long "pattern-matches"
          <> help "also generate tags for constructors and pattern synonyms matched by patterns"
        )

derivedInstancesParser :: Parser DerivedInstances
derivedInstancesParser =
        bool ExcludeDerivedInstances IncludeDerivedInstances
    <$> switch (
             short 'D'
          <> long "derived-instances"
          <> help "also generate tags for derived instances, from deriving clauses and standalone deriving declarations"
        )

filterParser :: Parser Filter
filterParser =
        bool RemoveTerms RetainAll
    <$> switch (
             short 'F'
          <> long "no-filter"
          <> help "retain both signatures and definitions instead of filtering redundant tags"
        )

-- | /ghc-tags-plugin/ options
--
data Options f = Options
  { etags    :: Bool
    -- ^ if 'True' use emacs tags file format, the default is 'False'.

  , stream   ::   Bool
    -- ^ be default we read the tags file and overwrite it.  When this option
    -- is on, we stream tags from it while interleaving the tags found in the
    -- current module to a new destination, which is then moved to the tags
    -- file destination.

  , filePath :: f FilePath
    -- ^ file path to the tags file, relative to @cabal.project@ or @stack.yaml@.
    -- If neither is found, use the @*.cabal@ package directory and warn. The
    -- default is either 'tags' (if 'etags' if 'False') or 'TAGS' otherwise.

  , debug :: Bool

  , qualified :: Bool
    -- ^ Also generate module-qualified aliases alongside ordinary names.

  , exportedOnly :: Bool
    -- ^ Only generate tags for exported declarations.

  , noLocals :: Bool
    -- ^ Exclude bindings nested inside declarations.

  , patternMatches :: PatternMatches
    -- ^ Also generate tags for constructors and pattern synonyms matched by
    -- patterns; disabled by default.

  , derivedInstances :: DerivedInstances
    -- ^ Also generate tags for derived instances, from deriving clauses and
    -- standalone deriving declarations; disabled by default.

  , filterOption :: Filter
    -- ^ Retain signatures and definitions; filtering is enabled by default.
  }

deriving instance Show (Options Identity)


parseOtions :: Parser (Options Last)
parseOtions = Options
         <$> etagsParser
         -- allow to pass the argument multiple times
         <*> streamParser
         <*> (foldMap (Last . Just) <$> many filePathParser)
         <*> debugParser
         <*> qualifiedParser
         <*> exportedOnlyParser
         <*> noLocalsParser
         <*> patternMatchesParser
         <*> derivedInstancesParser
         <*> filterParser


parserInfo :: ParserInfo (Options Last)
parserInfo = info (parseOtions <**> helper) $
       progDesc "write tags from ghc abstract syntax tree"
    <> fullDesc


runOptionParser :: [String]
                -> ParserResult (Options Identity)
runOptionParser = fmap defaultOptions . execParserPure defaultPrefs parserInfo
  where
    defaultOptions :: Options Last -> Options Identity
    defaultOptions Options { etags, stream, filePath, debug, qualified, exportedOnly, noLocals, patternMatches, derivedInstances, filterOption } =
        Options {
            etags,
            stream,
            filePath = Identity filePath',
            debug,
            qualified,
            exportedOnly,
            noLocals,
            patternMatches,
            derivedInstances,
            filterOption
          }
      where
        filePath' =
          case filePath of
            Last Nothing   -> bool "tags" "TAGS" etags
            Last (Just fp) -> fp
