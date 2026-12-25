{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Parse and combine a stream of tags.
--
module GhcTags.Stream
    ( tagParser
    , tagParserWithWarnings
    , ParsingError (..)
    , combineTagsStream
    , combineTagsPipe
    , runCombineTagsPipe
    ) where

import           Control.Exception (throwIO)
import           Control.Monad.IO.Class (MonadIO (..))
import           Data.ByteString (ByteString)
import           Data.Attoparsec.ByteString (Parser)
import           Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Builder as BS
import           Data.Foldable (traverse_)
import           Data.Functor (($>))
import           System.IO
import           System.OsPath (OsPath)

import           Pipes ((>->), (~>))
import qualified Pipes as Pipes
import qualified Pipes.Attoparsec as Pipes.AP
import           Pipes.Attoparsec (ParsingError (..))
import qualified Pipes.ByteString as Pipes.BS

import           GhcTags.Tag
import qualified GhcTags.Utils as Utils


-- | Parse a stream of tags, coming from a 'Text' producer.
-- Skips malformed lines and continues parsing. Use 'tagParserWithWarnings' to
-- report skipped records. I/O exceptions still propagate to the consumer.
--
tagParser :: MonadIO m
          => Parser (Maybe (Tag tk))
          -- ^ Parse a single tag.  For Vim this returns should parse a single
          -- line and return the tag, e.g  'parseTagLine'.
          -> Pipes.Producer ByteString m ()
          -> Pipes.Producer (Tag tk) m ()
tagParser = tagParserWithWarnings (const (pure ()))


-- | Recover a stream of tags and report every skipped line.
tagParserWithWarnings :: MonadIO m
                      => (String -> m ())
                      -> Parser (Maybe (Tag tk))
                      -> Pipes.Producer ByteString m ()
                      -> Pipes.Producer (Tag tk) m ()
tagParserWithWarnings report parser producer = do
      Pipes.for
        (Pipes.AP.parsed (Utils.parseLine parser) producer)
        (\case
          Left err -> Pipes.lift (report err)
          -- ignore header lines
          Right (Just tag) -> Pipes.yield tag
          Right Nothing   -> pure ())
  >>= \case
        Left (err, _) -> liftIO (throwIO err)
        Right ()      -> pure ()


-- | Merge a sorted stream of old tags with sorted new tags from one module.
-- Replaces that module's old tags and removes duplicate output tags, including
-- when the old stream is empty. The comparison must be consistent with equality.
combineTagsStream
    :: forall m (tk :: TAG_KIND). Monad m
    => (Tag tk -> Tag tk -> Ordering)
    -> OsPath -- ^ normalised module path, relative to the tags file directory
    -> [Tag tk]   -- ^ new tags, sorted by the supplied comparison
    -> Pipes.Producer (Tag tk) m () -- ^ sorted old tags
    -> Pipes.Producer (Tag tk) m ()
combineTagsStream compareFn modPath new old =
    merge new old >-> deduplicateTags compareFn modPath
  where
    -- Pass the remaining new tags as an argument: 'Pipes.runStateP' is many times
    -- slower.
    merge :: [Tag tk]
          -> Pipes.Producer (Tag tk) m ()
          -> Pipes.Producer (Tag tk) m ()
    merge as tags =
      Pipes.lift (Pipes.next tags) >>= \case
        Left ()            -> traverse_ Pipes.yield as
        Right (tag, tags') -> do
          as' <- combineTagsPipe compareFn modPath tag as
          merge as' tags'


-- Equal tags have equal sorting keys, so only the current comparison group
-- needs to be remembered. Keep distinct tags with equal keys: compareTags
-- does not compare fields or definitions.  Only deduplicate groups that
-- contain at least one new (modPath) tag; old-only groups are preserved as-is
-- because etags loses tagKind on round-trip, making formerly-distinct tags
-- look identical after parsing.
deduplicateTags :: Monad m
                => (Tag tk -> Tag tk -> Ordering)
                -> OsPath
                -> Pipes.Pipe (Tag tk) (Tag tk) m r
deduplicateTags compareFn modPath = go [] False
  where
    isNew t  = modPath == getTagFilePath (tagFilePath t)
    go seen hasNew = do
      tag <- Pipes.await
      let inGroup = case seen of
            previous : _ | compareFn previous tag == EQ -> True
            _ -> False
      if inGroup
        then let hasNew' = hasNew || isNew tag
             in if hasNew' && tag `elem` seen
                then go seen hasNew'
                else Pipes.yield tag >> go (tag : seen) hasNew'
        else Pipes.yield tag >> go [tag] (isNew tag)


-- | One merge step for an old tag. This does not deduplicate the complete
-- output; use 'combineTagsStream' for a complete merge.
--
combineTagsPipe
    :: forall m (tk :: TAG_KIND).  Applicative m
    => (Tag tk -> Tag tk -> Ordering)
    -> OsPath -- ^ normalised module path, relative to the tags file directory
    -> Tag tk      -- ^ tag read from disc
    -> [Tag tk]    -- ^ new tags
    -> Pipes.Producer (Tag tk) m [Tag tk]
combineTagsPipe compareFn modPath = go
  where
    go :: Tag tk -> [Tag tk]
       -> Pipes.Producer (Tag tk) m [Tag tk]

    -- Omit only tags pointing to the exact module path. Both paths are
    -- normalised and relative to the tags file directory.
    go tag as
      | modPath == getTagFilePath (tagFilePath tag)
      = pure as

    go tag as@(a : as')
      | otherwise = case a `compareFn` tag of
          LT -> Pipes.yield a >> go tag as'
          EQ -> Pipes.yield a $> as'
          GT -> Pipes.yield tag $> as

    go tag [] = Pipes.yield tag $> []


-- | Run 'combineTagsPipe' and write its output to a handle.  It returns the
-- remaining new tags: pass them on with the next tag read from disc, and write
-- them after the last one.
--
runCombineTagsPipe
    :: MonadIO m
    => Handle
    -> (Tag tk -> Tag tk -> Ordering)
    -> (Tag tk -> Builder)
    -> OsPath
    -> Tag tk      -- ^ tag read from disc
    -> [Tag tk]    -- ^ new tags
    -> Pipes.Effect m [Tag tk]
runCombineTagsPipe writeHandle compareFn formatTag modPath tag =
       combineTagsPipe compareFn modPath tag
    ~> Pipes.yield . BS.toLazyByteString . formatTag
    ~> (\bs -> Pipes.BS.fromLazy bs)
    ~> (\bs -> Pipes.yield bs >-> Pipes.BS.toHandle writeHandle)
