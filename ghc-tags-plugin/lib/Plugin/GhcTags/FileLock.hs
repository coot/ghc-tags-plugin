{-# LANGUAGE CPP #-}

module Plugin.GhcTags.FileLock
  ( withFileLock_
  , withTagsFileLock
  , tagsLockFilePath
  , LockMode (..)
  ) where

import           Control.Exception
import           System.Directory
import           System.FilePath ((</>), takeFileName)
#if !defined(mingw32_HOST_OS)
import           Data.Bits ((.|.))
import           Foreign.C.Error (throwErrnoIfMinus1Retry)
import           GHC.IO.Device (IODeviceType (RegularFile))
import           GHC.IO.FD (FD (FD))
import           GHC.IO.Handle.FD (mkHandleFromFD)
import           System.IO (Handle, IOMode (ReadWriteMode), hClose)
import           System.Posix.Internals (c_safe_open, o_CREAT, o_RDWR, withFilePath)
import           Lukko hiding (FD)
#else
import           Lukko
#endif

import           Plugin.GhcTags.Directory

-- | 'flock' base lock (on posix) or `LockFileEx` on Windows.
--
withFileLock_ :: FilePath
              -> LockMode
              -> IO a
              -> IO a
withFileLock_ path mode io =
  withLockFile path $ \h ->
      -- lock the file using internal bracket, so if `fdLock` throws, we will
      -- still close the file handle.
      bracket_
        (fdLock h mode)
        (fdUnlock h)
        io
  where
#if defined(mingw32_HOST_OS)
    withLockFile file = bracket (fdOpen file) fdClose
#else
    withLockFile file action =
      bracket
        (openLockFile file)
        hClose
        (\h -> handleToFd h >>= action)


-- | A workaround for 'fdOpen' from @lukko-0.1.2@.  It passes the path to C using
-- 'Foreign.C.String.withCString', which drops characters that stand for bytes GHC
-- could not decode in the current locale, e.g. all bytes which are not ASCII in
-- the C locale.  'withFilePath' restores these bytes.  Once @lukko@ does the same,
-- this function can be replaced with 'fdOpen'.
--
-- On Windows 'fdOpen' passes the path as UTF-16, so it doesn't have this problem.
-- There this function would fail with the native I/O manager, which doesn't support
-- handles made from an 'FD'.
--
-- @lukko@ does not export the constructor of its @FD@, but it can get one from
-- a 'Handle'.  We cannot use 'System.IO.openFile': it throws \"file is locked\" if
-- another thread has the file open, while with @ghc -j@ threads need to wait for
-- the lock.
--
openLockFile :: FilePath -> IO Handle
openLockFile path = do
    fd <- withFilePath path $ \cpath ->
      throwErrnoIfMinus1Retry "open" $
        c_safe_open cpath (o_RDWR .|. o_CREAT) 0o666
    mkHandleFromFD (FD fd 0) RegularFile path ReadWriteMode False Nothing
#endif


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
    dir <- createPluginDirectory canonical
    pure $ dir </> takeFileName canonical ++ ".lock"
