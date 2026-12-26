{-# LANGUAGE BangPatterns        #-}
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
    , combineCTagsStream
    , combineTagsPipe
    , runCombineTagsPipe
    ) where

import           Prelude hiding (lines)
import           Control.Applicative (many)
import           Control.Exception (throwIO)
import           Control.Monad (foldM, unless)
import           Control.Monad.IO.Class (MonadIO (..))
import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import           Data.Attoparsec.ByteString (Parser)
import qualified Data.Attoparsec.ByteString as AB
import           Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Builder as BS
import           Data.Foldable (traverse_)
import           Data.Functor (($>))
import           Data.Maybe (listToMaybe)
import qualified Data.Text.Encoding as Text
import           System.IO
import           System.OsPath (OsPath)

import           Pipes ((>->), (~>))
import qualified Pipes as Pipes
import qualified Pipes.Attoparsec as Pipes.AP
import           Pipes.Attoparsec (ParsingError (..))
import qualified Pipes.ByteString as Pipes.BS
import qualified Pipes.Prelude as Pipes (map)

import qualified GhcTags.CTag as CTag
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
    merge new old >-> deduplicateTags Just compareFn modPath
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


-- | Like 'combineTagsStream' for a ctags file: it reads the old tags and writes the
-- combined ones, without headers.  The result is the same, but it is much faster,
-- because most lines are copied without parsing them.
--
-- A line is parsed only if the next new tag might have to be written before it or
-- instead of it, or if it would not be written in the same way as it was, see
-- 'CTag.canonicalLine'.
--
combineCTagsStream
    :: forall m. MonadIO m
    => (String -> m ())
    -- ^ report a skipped line
    -> OsPath -- ^ normalised module path, relative to the tags file directory
    -> [CTag] -- ^ new tags, sorted by 'CTag.compareTags'
    -> Pipes.Producer ByteString m () -- ^ sorted ctags file
    -> Pipes.Producer ByteString m ()
combineCTagsStream report modPath new old =
        mergeFile new (wholeLines old)
    >-> deduplicateTags (either (const Nothing) Just) CTag.compareTags modPath
    >-> Pipes.map (either id formatTag)
  where
    modPathBytes :: ByteString
    modPathBytes = Utils.filePathToBytes modPath

    nameBytes :: CTag -> ByteString
    nameBytes = Text.encodeUtf8 . getTagName . tagName

    formatTag :: CTag -> ByteString
    formatTag = BSL.toStrict . BS.toLazyByteString . CTag.formatTag

    -- 'Left' are lines which were not parsed
    mergeFile :: [CTag]
              -> Pipes.Producer ByteString m ()
              -> Pipes.Producer (Either ByteString CTag) m ()
    mergeFile as stream =
      Pipes.lift (Pipes.next stream) >>= \case
        Left () ->
          traverse_ (Pipes.yield . Right) as
        Right (lines, stream') -> do
          as' <- mergeLines as lines
          mergeFile as' stream'

    -- Merge a block of lines, usually a few hundred of them.
    mergeLines :: [CTag]
               -> ByteString
               -> Pipes.Producer (Either ByteString CTag) m [CTag]
    mergeLines as lines = go 0
      where
        nextName = nameBytes <$> listToMaybe as

        -- 'n' is how many bytes at the start of 'lines' can be copied.  They are copied
        -- together, which is faster than line by line.
        go :: Int
           -> Pipes.Producer (Either ByteString CTag) m [CTag]
        go !n
          | BS.null rest = as <$ copy n
          | otherwise    =
              case CTag.canonicalLine line of
                Just (CTag.CanonicalLine name path)
                  | path == modPathBytes
                    -- drop old tag, new tags are written in their place by
                    -- 'mergeParsed' or at the end of the file
                    -> copy n
                    *> mergeLines as rest'

                  | maybe True (name <) nextName
                    -- it is before all new tags which are left: copy it later,
                    -- together with the next lines
                    -> go (n + BS.length line)

                _   -> do
                  -- new tags might have to be written before this line or
                  -- instead of it, or it is not canonical: parse it
                  copy n
                  as' <- mergeParsed as line
                  mergeLines as' rest'
          where
            rest          = BS.drop n lines
            (line, rest') = splitLine rest

        copy 0 = pure ()
        copy n = Pipes.yield (Left (BS.take n lines))

    -- There can be more lines, if they end with a single `\r`.
    mergeParsed :: [CTag]
                -> ByteString
                -> Pipes.Producer (Either ByteString CTag) m [CTag]
    mergeParsed as bytes =
      case AB.parseOnly (many (Utils.parseLine CTag.parseTagLine) <* AB.endOfInput) bytes of
        Left err     -> as <$ Pipes.lift (report err)
        Right parsed -> foldM mergeLine as parsed

    mergeLine :: [CTag]
              -> Either String (Either CTag.Header CTag)
              -> Pipes.Producer (Either ByteString CTag) m [CTag]
    mergeLine as = \case
      Left err ->
        as <$ Pipes.lift (report err)
      Right (Left _) ->
        -- drop old headers
        pure as
      Right (Right tag) ->
        -- combine parsed tags with new tags
        Pipes.for (combineTagsPipe CTag.compareTags modPath tag as)
                  (Pipes.yield . Right)

    splitLine :: ByteString -> (ByteString, ByteString)
    splitLine bs = case BSC.elemIndex '\n' bs of
      Nothing -> (bs, BS.empty)
      Just i  -> BS.splitAt (i + 1) bs


-- | Split a stream only at ends of lines.  Each block it yields can have many
-- lines.
--
wholeLines :: forall m. Monad m
           => Pipes.Producer ByteString m ()
           -> Pipes.Producer ByteString m ()
wholeLines = go []
  where
    -- the first argument is the start of a line, in reversed order
    go :: [ByteString]
       -> Pipes.Producer ByteString m ()
       -> Pipes.Producer ByteString m ()
    go chunks input =
      Pipes.lift (Pipes.next input) >>= \case
        Left ()               -> yieldBlock chunks
        Right (chunk, input') ->
          case BSC.elemIndexEnd '\n' chunk of
            Nothing -> go (chunk : chunks) input'
            Just i  -> do
              let (chunk', rest) = BS.splitAt (i + 1) chunk
              yieldBlock (chunk' : chunks)
              go [rest] input'

    yieldBlock :: [ByteString] -> Pipes.Producer ByteString m ()
    yieldBlock chunks = unless (BS.null bs) (Pipes.yield bs)
      where
        bs = BS.concat (reverse chunks)


-- Equal tags have equal sorting keys, so only the current comparison group
-- needs to be remembered. Keep distinct tags with equal keys: compareTags
-- does not compare fields or definitions.  Only deduplicate groups that
-- contain at least one new (modPath) tag; old-only groups are preserved as-is
-- because etags loses tagKind on round-trip, making formerly-distinct tags
-- look identical after parsing.
--
-- Other elements of the stream are passed through, and end the current group.
deduplicateTags :: forall m a r (tk :: TAG_KIND). Monad m
                => (a -> Maybe (Tag tk))
                -> (Tag tk -> Tag tk -> Ordering)
                -> OsPath
                -> Pipes.Pipe a a m r
deduplicateTags toTag compareFn modPath = go [] False
  where
    isNew :: Tag tk -> Bool
    isNew t  = modPath == getTagFilePath (tagFilePath t)

    go :: [Tag tk]
       -> Bool
       -> Pipes.Pipe a a m r
    go seen hasNew = do
      a <- Pipes.await
      case toTag a of
        -- not a tag, e.g. lines copied by 'combineCTagsStream': they have no tags of
        -- the module, so there is nothing to deduplicate.  The next tag starts a
        -- new group.
        Nothing  -> Pipes.yield a
                 >> go [] False

        Just tag -> do
          let inGroup = case seen of
                previous : _ | EQ <- compareFn previous tag
                  -> True
                _ -> False
          if inGroup
            then
              let hasNew' = hasNew || isNew tag in
              if hasNew' && tag `elem` seen
                then go seen hasNew'
                else Pipes.yield a
                  >> go (tag : seen) hasNew'
            else Pipes.yield a >> go [tag] (isNew tag)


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
