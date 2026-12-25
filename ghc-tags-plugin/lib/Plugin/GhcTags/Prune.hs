{-# LANGUAGE NamedFieldPuns #-}

-- | Remove tags of source files which no longer exist.
--
module Plugin.GhcTags.Prune
  ( Pruned (..)
  , pruneTagsFile
  ) where

import qualified Data.ByteString         as BS
import qualified Data.ByteString.Builder as BB
import           Control.Monad (filterM)
import           Data.Either (rights)
import           Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import           System.Directory.OsPath (getModificationTime)
import           System.IO.Error (isDoesNotExistError, tryIOError)
import           System.OsPath (OsPath)
import qualified System.OsPath as OsPath

import qualified GhcTags.CTag as CTag
import qualified GhcTags.ETag as ETag
import           GhcTags.Tag (Tag (..), TagFilePath (..))
import           GhcTags.Utils (decodeText, filePathToBytes)

import           Plugin.GhcTags.AtomicFile


-- | Result of a successful 'pruneTagsFile'.
--
data Pruned = Pruned
  { prunedFiles    :: [FilePath]
    -- ^ missing source files, as recorded in the tags file.  When there are
    -- none, the tags file is not written.
  , prunedWarnings :: [String]
    -- ^ malformed parts of the tags file, which were dropped when it was
    -- written.
  }
  deriving (Eq, Show)


-- | Remove tags of missing source files from an existing tags file.  A file
-- which cannot be parsed is left untouched.
--
-- The caller must hold the lock of the tags file.
--
pruneTagsFile :: Bool
              -- ^ 'True' for etags, 'False' for ctags
              -> FilePath
              -- ^ tags file
              -> IO (Either String Pruned)
pruneTagsFile etags tagsFile = do
    tagsDir <- OsPath.takeDirectory <$> OsPath.encodeUtf tagsFile
    content <- BS.readFile tagsFile
    if etags
      then ETag.parseTagsFileRecovering content
       >>= traverse (prune tagsDir id
                           (\missing -> ETag.formatETagsFile . filter (keepTag missing)))
      else CTag.parseTagsFileRecovering content
       >>= traverse (prune tagsDir rights
                           (\missing -> CTag.formatTagsFile . filter (either (const True) (keepTag missing))))
  where
    keepTag :: Set TagFilePath -> Tag tk -> Bool
    keepTag missing Tag { tagFilePath } = tagFilePath `Set.notMember` missing

    prune :: OsPath
          -> (a -> [Tag tk])
          -> (Set TagFilePath -> a -> BB.Builder)
          -> ([String], a)
          -> IO Pruned
    prune tagsDir getTags format (warnings, parsed) = do
      -- a set, to check each file only once
      missing <- fmap Set.fromDistinctAscList
               . filterM (isMissing tagsDir)
               . Set.toAscList
               . Set.fromList
               . map tagFilePath
               $ getTags parsed
      if Set.null missing
        then pure (Pruned [] [])
        else do
          withAtomicFile tagsFile $ \h ->
            True <$ BB.hPutBuilder h (format missing parsed)
          pure Pruned
            { prunedFiles    = map displayPath (Set.toAscList missing)
            , prunedWarnings = warnings
            }


-- | 'True' only if the system reports that the file does not exist.  When the
-- check fails for another reason, e.g. a directory on the path cannot be
-- searched, the file might still exist, so its tags are kept.  'doesFileExist'
-- returns 'False' in both cases, so it cannot tell them apart.
--
isMissing :: OsPath
          -- ^ directory of the tags file
          -> TagFilePath
          -> IO Bool
isMissing tagsDir (TagFilePath path) =
    either isDoesNotExistError (const False)
      <$> tryIOError (getModificationTime (tagsDir OsPath.</> path))


displayPath :: TagFilePath -> FilePath
displayPath =
    Text.unpack
  . decodeText
  . filePathToBytes
  . getTagFilePath
