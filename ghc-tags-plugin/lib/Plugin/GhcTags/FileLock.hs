module Plugin.GhcTags.FileLock
  ( withFileLock_
  , withTagsFileLock
  , tagsLockFilePath
  , LockMode (..)
  ) where

import           Control.Exception
import           System.Directory
import           System.FilePath ((</>), takeFileName)
import           Lukko

import           Plugin.GhcTags.Directory

-- | 'flock' base lock (on posix) or `LockFileEx` on Windows.
--
withFileLock_ :: FilePath
              -> LockMode
              -> IO a
              -> IO a
withFileLock_ path mode io =
  bracket
    (fdOpen path)
    fdClose
    $ \h ->
      -- lock the file using internal bracket, so if `fdLock` throws, we will
      -- still close the file handle.
      bracket_
        (fdLock h mode)
        (fdUnlock h)
        io


-- | Take the lock guarding a tags file.
--
withTagsFileLock :: FilePath
                 -> LockMode
                 -> IO a
                 -> IO a
withTagsFileLock tagsFile mode io = do
    path <- tagsLockFilePath tagsFile
    withFileLock_ path mode io


-- | Lock file for a tags file, kept in its 'pluginDirectory', which is created
-- if needed.
--
-- The path is derived from the canonical path, so all symlinks pointing to the
-- same tags file agree on the lock.
--
tagsLockFilePath :: FilePath -> IO FilePath
tagsLockFilePath tagsFile = do
    canonical <- canonicalizePath tagsFile
    let dir = pluginDirectory canonical
    createDirectoryIfMissing False dir
    pure $ dir </> takeFileName canonical ++ ".lock"
