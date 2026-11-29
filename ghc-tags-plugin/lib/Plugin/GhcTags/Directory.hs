module Plugin.GhcTags.Directory (pluginDirectory) where

import System.FilePath (takeDirectory, (</>))

-- | Directory holding the lock and temporary files for tags files in the same
-- directory.  It must be on the same filesystem as the tags file for the
-- rename of a temporary file to be atomic, hence a subdirectory rather than
-- a system temp directory.  It is left in place: removing it could race with
-- an update of another tags file in the same directory.
pluginDirectory :: FilePath -> FilePath
pluginDirectory tagsFile = takeDirectory tagsFile </> ".ghc-tags-plugin"
