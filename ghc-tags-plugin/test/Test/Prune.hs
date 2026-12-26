module Test.Prune (tests) where

import qualified Data.ByteString         as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy    as BSL
import           Data.List (sortBy)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import           System.Directory.OsPath (copyFile, createDirectoryIfMissing)
import           System.FilePath (joinPath, (</>))
import           System.IO.Temp (withSystemTempDirectory)
import qualified System.OsPath as OsPath

import           Test.Tasty (TestTree, testGroup)
import           Test.Tasty.QuickCheck

import qualified GhcTags.CTag as CTag
import qualified GhcTags.ETag as ETag
import           GhcTags.Tag
import           GhcTags.Utils (filePathFromBytes)

import           Plugin.GhcTags.Prune


tests :: TestTree
tests = testGroup "Prune"
    [ testProperty "removes exactly the tags of missing files" prop_prune
    ]


-- | Source file path, relative to the tags file.  Like in tags files written by
-- the plugin, directories are separated the way the system does it.
--
newtype SourcePath = SourcePath { getSourcePath :: FilePath }
  deriving (Eq, Ord, Show)

instance Arbitrary SourcePath where
  arbitrary = do
    dirs <- elements [[], ["src"], ["src", "Data"], ["other package"]]
    name <- elements ["A", "B", "C", "Λ"]
    pure $ SourcePath (joinPath (dirs ++ [name ++ ".hs"]))
  shrink path = [ SourcePath "A.hs" | path /= SourcePath "A.hs" ]


data SourceFile = Present | Missing
  deriving (Eq, Show)

instance Arbitrary SourceFile where
  arbitrary = elements [Present, Missing]
  shrink Missing = [Present]
  shrink Present = []


data Format = CTags | ETags
  deriving (Eq, Show)

instance Arbitrary Format where
  arbitrary = elements [CTags, ETags]
  shrink ETags = [CTags]
  shrink CTags = []


-- | Source files recorded in a tags file, with the number of their tags.
--
newtype Project = Project (Map SourcePath (SourceFile, Positive Int))
  deriving (Eq, Show)

instance Arbitrary Project where
  arbitrary = Project <$> arbitrary
  shrink (Project files) = Project <$> shrink files


-- | Contents of the tags file.
--
formatProject :: Format -> Project -> BS.ByteString
formatProject format (Project files) =
    BSL.toStrict . BB.toLazyByteString $ case format of
      CTags -> CTag.formatTagsFile $
                  Left  (CTag.Header CTag.FileSorted Nothing 1 Text.empty)
                : map Right (sortBy CTag.compareTags (tags NoTagDefinition (TagFields [])))
      ETags -> ETag.formatETagsFile $
                 sortBy ETag.compareTags (tags NoTagDefinition NoTagFields)
  where
    tags :: TagDefinition tk -> TagFields tk -> [Tag tk]
    tags definition fields =
      [ Tag { tagName       = TagName (Text.pack ("tag" ++ show n))
            , tagKind       = NoKind
            , tagFilePath   = TagFilePath (filePathFromBytes (Text.encodeUtf8 (Text.pack path)))
            , tagAddr       = TagLineCol n 0
            , tagDefinition = definition
            , tagFields     = fields
            }
      | (SourcePath path, (_, Positive count)) <- Map.toList files
      , n <- [1 .. count]
      ]


prop_prune :: Format -> Project -> Property
prop_prune format project@(Project files) =
    checkCoverage
    $ cover 4 (Map.null missing) "nothing to prune"
    $ cover 30 (not (Map.null missing) && not (Map.null present)) "some files missing"
    $ ioProperty $ withSystemTempDirectory "ghc-tags-prune" $ \dir -> do
        let tagsFile = dir </> "tags"
        BS.writeFile tagsFile (formatProject format project)
        mapM_ (createSource dir tagsFile) (Map.keys present)
        result  <- pruneTagsFile (format == ETags) tagsFile
        content <- BS.readFile tagsFile
        pure $ result  === Right (Pruned (map getSourcePath (Map.keys missing)) [])
          .&&. content === formatProject format (Project present)
  where
    (present, missing) = Map.partition ((== Present) . fst) files

    -- 'OsPath' is always encoded in UTF-8 on POSIX, whatever the locale is.
    createSource dir tagsFile (SourcePath path) = do
      from <- OsPath.encodeUtf tagsFile
      to   <- OsPath.encodeUtf (dir </> path)
      createDirectoryIfMissing True (OsPath.takeDirectory to)
      copyFile from to
