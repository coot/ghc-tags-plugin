module Plugin.GhcTags.Directory
  ( pluginDirectory
  , createPluginDirectory
  ) where

import Control.Monad (unless)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (catchIOError)

-- | Directory holding the lock and temporary files for tags files in the same
-- directory.  It must be on the same filesystem as the tags file for the
-- rename of a temporary file to be atomic, hence a subdirectory rather than
-- a system temp directory.  It is left in place: removing it could race with
-- an update of another tags file in the same directory.
pluginDirectory :: FilePath -> FilePath
pluginDirectory tagsFile = takeDirectory tagsFile </> ".ghc-tags-plugin"


-- | Create 'pluginDirectory' if it is missing, with a @.gitignore@ file which
-- makes @git@ ignore the whole directory.
createPluginDirectory :: FilePath -> IO FilePath
createPluginDirectory tagsFile = do
    createDirectoryIfMissing False dir
    exists <- doesFileExist gitignore
    -- It is not essential, and writing it can fail if another module is
    -- compiled concurrently, so ignore errors.
    unless exists $
      writeFile gitignore "*\n" `catchIOError` \_ -> pure ()
    pure dir
  where
    dir = pluginDirectory tagsFile
    gitignore = dir </> ".gitignore"
