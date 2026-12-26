module Test.Options (tests) where

import Data.Maybe (maybeToList)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck hiding (Success)

import Plugin.GhcTags.Options


tests :: TestTree
tests = testGroup "Options"
    [ testProperty "filtering defaults on and accepts both disabling flags" prop_filterOptions
    , testProperty "pattern matches default off and accept both enabling flags" prop_patternMatchesOptions
    , testProperty "derived instances default off and accept both enabling flags" prop_derivedInstancesOptions
    , testProperty "pruning defaults off and accepts both enabling flags" prop_pruneOptions
    ]

-- | How a switch is passed: not at all, or using its long or short form.
data SwitchArg = NoArg | LongArg | ShortArg
  deriving (Show, Eq)

instance Arbitrary SwitchArg where
  arbitrary = elements [NoArg, LongArg, ShortArg]
  shrink LongArg  = [ShortArg, NoArg]
  shrink ShortArg = [NoArg]
  shrink NoArg    = []


filterFlagToFlag :: SwitchArg -> Maybe String
filterFlagToFlag LongArg  = Just "--no-filter"
filterFlagToFlag ShortArg = Just "-F"
filterFlagToFlag NoArg    = Nothing

filterFlagToFilter :: SwitchArg -> Filter
filterFlagToFilter LongArg  = RetainAll
filterFlagToFilter ShortArg = RetainAll
filterFlagToFilter NoArg    = RemoveTerms


prop_filterOptions :: SwitchArg -> Property
prop_filterOptions flag =
    let args = maybeToList (filterFlagToFlag flag)
    in checkCoverage
       $ cover 10 (flag == NoArg) "default"
       $ cover 10 (flag == LongArg) "long flag"
       $ cover 10 (flag == ShortArg) "short flag"
       $ case runOptionParser args of
           Success options ->
             filterOption options
             ===
             filterFlagToFilter flag
           _ -> counterexample ("Failed to parse " ++ show args) False


patternMatchesFlagToFlag :: SwitchArg -> Maybe String
patternMatchesFlagToFlag LongArg  = Just "--pattern-matches"
patternMatchesFlagToFlag ShortArg = Just "-p"
patternMatchesFlagToFlag NoArg    = Nothing

patternMatchesFlagToPatternMatches :: SwitchArg -> PatternMatches
patternMatchesFlagToPatternMatches LongArg  = IncludePatternMatches
patternMatchesFlagToPatternMatches ShortArg = IncludePatternMatches
patternMatchesFlagToPatternMatches NoArg    = ExcludePatternMatches


prop_patternMatchesOptions :: SwitchArg -> Property
prop_patternMatchesOptions flag =
    let args = maybeToList (patternMatchesFlagToFlag flag)
    in checkCoverage
       $ cover 10 (flag == NoArg) "default"
       $ cover 10 (flag == LongArg) "long flag"
       $ cover 10 (flag == ShortArg) "short flag"
       $ case runOptionParser args of
           Success options ->
             patternMatches options
             ===
             patternMatchesFlagToPatternMatches flag
           _ -> counterexample ("Failed to parse " ++ show args) False


derivedInstancesFlagToFlag :: SwitchArg -> Maybe String
derivedInstancesFlagToFlag LongArg  = Just "--derived-instances"
derivedInstancesFlagToFlag ShortArg = Just "-D"
derivedInstancesFlagToFlag NoArg    = Nothing

derivedInstancesFlagToDerivedInstances :: SwitchArg -> DerivedInstances
derivedInstancesFlagToDerivedInstances LongArg  = IncludeDerivedInstances
derivedInstancesFlagToDerivedInstances ShortArg = IncludeDerivedInstances
derivedInstancesFlagToDerivedInstances NoArg    = ExcludeDerivedInstances


prop_derivedInstancesOptions :: SwitchArg -> Property
prop_derivedInstancesOptions flag =
    let args = maybeToList (derivedInstancesFlagToFlag flag)
    in checkCoverage
       $ cover 10 (flag == NoArg) "default"
       $ cover 10 (flag == LongArg) "long flag"
       $ cover 10 (flag == ShortArg) "short flag"
       $ case runOptionParser args of
           Success options ->
             derivedInstances options
             ===
             derivedInstancesFlagToDerivedInstances flag
           _ -> counterexample ("Failed to parse " ++ show args) False


pruneFlagToFlag :: SwitchArg -> Maybe String
pruneFlagToFlag LongArg  = Just "--prune"
pruneFlagToFlag ShortArg = Just "-P"
pruneFlagToFlag NoArg    = Nothing


prop_pruneOptions :: SwitchArg -> Property
prop_pruneOptions flag =
    let args = maybeToList (pruneFlagToFlag flag)
    in checkCoverage
       $ cover 10 (flag == NoArg) "default"
       $ cover 10 (flag == LongArg) "long flag"
       $ cover 10 (flag == ShortArg) "short flag"
       $ case runOptionParser args of
           Success options ->
             prune options
             ===
             (flag /= NoArg)
           _ -> counterexample ("Failed to parse " ++ show args) False
