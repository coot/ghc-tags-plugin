{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.Parser (tests) where

import qualified Data.ByteString as BS
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import           Data.Char (chr, isAscii, ord)
import           Data.Either (isRight)
import           Data.IORef
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import qualified Pipes
import qualified Pipes.Prelude as Pipes
import           Test.QuickCheck
import           Test.QuickCheck.Instances.ByteString ()
import           Test.Tasty (TestTree, testGroup)
import           Test.Tasty.QuickCheck (testProperty)

import qualified GhcTags.CTag as CTag
import qualified GhcTags.ETag as ETag
import           GhcTags.Stream (tagParserWithWarnings)
import           GhcTags.Tag

import           Test.Tag.Generators (fixText, genTextNonEmpty, makeTagFilePath)


tests :: TestTree
tests = testGroup "Whole-file parsing"
  [ testProperty "ctags round trip" prop_ctagsRoundTrip
  , testProperty "etags round trip" prop_etagsRoundTrip
  , testProperty "streaming ctags round trip across chunks" prop_streamRoundTrip
  , testProperty "ctags recovery supports all line endings across chunks" prop_ctagsLineEndings
  , testProperty "etags recovery supports all line endings" prop_etagsLineEndings
  , testProperty "text which is not valid UTF-8 is read as Latin-1" prop_latin1
  , testProperty "ctags recover after malformed lines" prop_ctagsMalformed
  , testProperty "ctags recover after malformed headers" prop_ctagsMalformedHeader
  , testProperty "etags recover within damaged sections" prop_etagsMalformed
  , testProperty "etags recover between sections" prop_etagsBetweenSections
  , testProperty "etags recover after damaged section headers" prop_etagsSectionHeader
  , testProperty "streaming ctags recover across chunks" prop_streamMalformed
  , testProperty "ctags recover before a truncated final tag" prop_ctagsTruncated
  , testProperty "etags recover before a truncated final tag" prop_etagsTruncated
  , testProperty "streaming ctags recover before a truncated final tag" prop_streamTruncated
  ]


-- A common model for both encodings. Restrict names to avoid ctags headers;
-- keep empty files and duplicate tags among the generated cases.
newtype ParserTags = ParserTags [(String, Positive Int)]
  deriving Show

instance Arbitrary ParserTags where
  arbitrary = ParserTags <$> listOf
    ((,) <$> (Text.unpack <$> genTextNonEmpty) <*> arbitrary)
  shrink (ParserTags tags) = ParserTags <$> shrinkList
    (\tag -> [(fixName name, line) | (name, line) <- shrink tag]) tags
    where
      fixName = Text.unpack . fixText . Text.pack


modelCTags :: ParserTags -> [CTag]
modelCTags (ParserTags tags) =
  [ Tag (TagName (Text.pack ("tag" ++ name))) NoKind (makeTagFilePath "A.hs")
        (TagLine line) NoTagDefinition (TagFields [])
  | (name, Positive line) <- tags
  ]


modelETags :: ParserTags -> [ETag]
modelETags (ParserTags tags) =
  [ Tag (TagName (Text.pack name)) NoKind (makeTagFilePath "A.hs")
        (TagLine line) NoTagDefinition NoTagFields
  | (name, Positive line) <- tags
  ]


encodeCTags :: [CTag] -> ByteString
encodeCTags = BL.toStrict . BB.toLazyByteString . foldMap CTag.formatTag


encodeETags :: [ETag] -> ByteString
encodeETags = BL.toStrict . BB.toLazyByteString . ETag.formatTagsFile


prop_ctagsRoundTrip :: ParserTags -> Property
prop_ctagsRoundTrip input = ioProperty $ do
  let tags = modelCTags input
      bytes = encodeCTags tags
  parsed <- CTag.parseTagsFile bytes
  parsedMap <- CTag.parseTagsFileMap bytes
  recovered <- CTag.parseTagsFileRecovering bytes
  pure $ conjoin
    [ parsed === Right (map Right tags)
    , property (isRight parsedMap)
    , recovered === Right ([], map Right tags)
    ]


prop_etagsRoundTrip :: ParserTags -> Property
prop_etagsRoundTrip input = ioProperty $ do
  let tags = modelETags input
      bytes = encodeETags tags
  parsed <- ETag.parseTagsFile bytes
  parsedMap <- ETag.parseTagsFileMap bytes
  recovered <- ETag.parseTagsFileRecovering bytes
  pure $ conjoin
    [ parsed === Right tags
    , property (isRight parsedMap)
    , recovered === Right ([], tags)
    ]


prop_streamRoundTrip :: ParserTags -> Positive Int -> Property
prop_streamRoundTrip input chunkSize = ioProperty $ do
  let tags = modelCTags input
      headers = BL.toStrict $ BB.toLazyByteString $
        CTag.formatHeader (CTag.Header CTag.FileFormat Nothing 2 "extended format")
  result <- parseStream chunkSize (headers <> encodeCTags tags)
  pure $ result === ([], tags)


prop_ctagsLineEndings :: ParserTags -> NonNegative Int -> Positive Int -> Property
prop_ctagsLineEndings input (NonNegative ending) chunkSize = ioProperty $ do
  let eol = ["\n", "\r", "\r\n"] !! (ending `mod` 3)
      convert = BS.intercalate eol . BS.split 10 . BS.filter (/= 13)
      ctags = modelCTags input
      cbytes = convert (encodeCTags ctags)
  cparsed <- CTag.parseTagsFileRecovering cbytes
  streamed <- parseStream chunkSize cbytes
  pure $ conjoin
    [ cparsed === Right ([], map Right ctags)
    , streamed === ([], ctags)
    ]


prop_etagsLineEndings :: ParserTags -> NonNegative Int -> Property
prop_etagsLineEndings input (NonNegative ending) = ioProperty $ do
  let eol = ["\n", "\r", "\r\n"] !! (ending `mod` 3)
      convert = BS.intercalate eol . BS.split 10 . BS.filter (/= 13)
      etags = modelETags input
  parsed <- ETag.parseTagsFileRecovering (convert (encodeETags etags))
  pure $ parsed === Right ([], etags)


-- Source files can have other encodings than UTF-8; `ctags` and `etags` copy
-- lines of them.
prop_latin1 :: ParserTags -> Property
prop_latin1 (ParserTags tags) = ioProperty $ do
  let input = ParserTags [(concatMap toLatin1 name, line) | (name, line) <- tags]
      ctags = map Right (modelCTags input)
      etags = modelETags input
      cbytes = encodeLatin1 (encodeCTags (modelCTags input))
      ebytes = encodeLatin1 (encodeETags etags)
  cparsed <- CTag.parseTagsFile cbytes
  crecovered <- CTag.parseTagsFileRecovering cbytes
  eparsed <- ETag.parseTagsFile ebytes
  erecovered <- ETag.parseTagsFileRecovering ebytes
  pure $ conjoin
    [ cparsed === Right ctags
    , crecovered === Right ([], ctags)
    , eparsed === Right etags
    , erecovered === Right ([], etags)
    ]
  where
    -- A Latin-1 character is not valid UTF-8 before an ASCII one.
    toLatin1 c | isAscii c = [c]
               | otherwise = [chr (0xa0 + ord c `mod` 0x60), '.']
    encodeLatin1 = BSC.pack . Text.unpack . Text.decodeUtf8


-- Insert a malformed line before, between or after valid tags. Encoding the
-- two halves separately also exercises boundaries between etags sections.
damagedFile :: ([tag] -> ByteString) -> [tag] -> NonNegative Int -> MalformedLine -> ByteString
damagedFile encode tags (NonNegative position) invalid =
  let (before, after) = splitAt (position `mod` (length tags + 1)) tags
  in encode before <> encodeMalformedLine invalid <> encode after


-- A line which ends after the tag name, the file path, or the separator before
-- the address.
data MalformedLine = MalformedLine ByteString Int
  deriving Show

instance Arbitrary MalformedLine where
  arbitrary = MalformedLine <$> arbitrary <*> choose (0, 2)
  shrink (MalformedLine bytes parts) =
    [MalformedLine bytes' parts' | (bytes', parts') <- shrink (bytes, parts)]


encodeMalformedLine :: MalformedLine -> ByteString
encodeMalformedLine (MalformedLine bytes parts) =
  -- Remove record delimiters; other bytes exercise malformed UTF-8 as well.
  BS.filter (`notElem` [1, 9, 10, 12, 13, 127]) bytes
    <> BS.concat (take parts ["\tA.hs", "\t"]) <> "\n"


prop_ctagsMalformed :: ParserTags -> NonNegative Int -> MalformedLine -> Property
prop_ctagsMalformed input position invalid = ioProperty $ do
  let bytes = damagedFile encodeCTags (modelCTags input) position invalid
  parsed <- CTag.parseTagsFileRecovering bytes
  pure $ counterexample (show bytes) $
    fmap (\(warnings, tags) -> (length warnings, tags)) parsed
      === Right (1, map Right (modelCTags input))


prop_ctagsMalformedHeader :: ParserTags -> NonNegative Int -> Bool -> Positive Int -> Property
prop_ctagsMalformedHeader input position missingValue chunkSize = ioProperty $ do
  let tags = modelCTags input
      -- The version of the format has to be a number.
      badHeader = "!_TAG_FILE_FORMAT" <> if missingValue then "\n" else "\tunknown\t//\n"
      (before, after) = splitAt (getNonNegative position `mod` (length tags + 1)) tags
      headerBytes = encodeCTags before <> badHeader <> encodeCTags after
  parsed <- CTag.parseTagsFileRecovering headerBytes
  (warnings, streamed) <- parseStream chunkSize headerBytes
  pure $ counterexample (show headerBytes) $ conjoin
    [ fmap (\(errors, recovered) -> (length errors, recovered)) parsed === Right (1, map Right tags)
    , (length warnings, streamed) === (1, tags)
    ]


prop_etagsMalformed :: ParserTags -> NonNegative Int -> MalformedLine -> Property
prop_etagsMalformed input position invalid = ioProperty $ do
  let tags = modelETags input
      -- Keep one section header, and insert damage among that section's rows.
      (marker, rest) = BS.break (== 10) (encodeETags tags)
      (header, _) = BS.break (== 10) (BS.drop 1 rest)
      prefix = if null tags then mempty else marker <> "\n" <> header <> "\n"
      bytes = prefix <> damagedFile encodeETagRows tags position invalid
  parsed <- ETag.parseTagsFileRecovering bytes
  pure $ counterexample (show bytes) $
    fmap (\(warnings, recovered) -> (length warnings, recovered)) parsed === Right (1, tags)


encodeETagRows :: [ETag] -> ByteString
encodeETagRows = BL.toStrict . BB.toLazyByteString . ETag.builder . foldMap ETag.formatTag


prop_etagsBetweenSections :: ParserTags -> NonNegative Int -> MalformedLine -> Property
prop_etagsBetweenSections input position invalid = ioProperty $ do
  let tags = modelETags input
      bytes = damagedFile encodeETags tags position invalid
  parsed <- ETag.parseTagsFileRecovering bytes
  pure $ counterexample (show bytes) $
    fmap (\(warnings, recovered) -> (length warnings, recovered)) parsed === Right (1, tags)


prop_etagsSectionHeader :: ParserTags -> ParserTags -> ParserTags -> Bool -> Bool -> Property
prop_etagsSectionHeader before damaged after missingHeader badMarker = ioProperty $ do
  let beforeTags = modelETags before
      afterTags = [tag { tagFilePath = makeTagFilePath "B.hs" } | tag <- modelETags after]
      marker = if badMarker then "\x0c damaged\n" else "\x0c\n"
      badHeader = marker <> if missingHeader then mempty else "bad section header\n"
      bytes = encodeETags beforeTags <> badHeader <> encodeETagRows (modelETags damaged)
                <> encodeETags afterTags
  parsed <- ETag.parseTagsFileRecovering bytes
  pure $ counterexample (show bytes) $
    fmap (\(warnings, recovered) -> (not (null warnings), recovered)) parsed
      === Right (True, beforeTags ++ afterTags)


prop_streamMalformed :: ParserTags -> NonNegative Int -> Positive Int -> MalformedLine -> Property
prop_streamMalformed input position chunkSize invalid = ioProperty $ do
  let bytes = damagedFile encodeCTags (modelCTags input) position invalid
  (warnings, tags) <- parseStream chunkSize bytes
  pure $ counterexample (show bytes) $ (length warnings, tags) === (1, modelCTags input)


prop_ctagsTruncated :: ParserTags -> Property
prop_ctagsTruncated input = ioProperty $ do
  let tags = modelCTags (nonEmptyTags input)
      -- Drop 2 bytes so the last tag is truncated on both LF and CRLF
      -- platforms: on LF this removes '\n' + one content byte; on CRLF it
      -- removes the full "\r\n" terminator.  Dropping only 1 byte leaves
      -- '\r' on CRLF platforms, which endOfLine accepts as a valid
      -- terminator and the record parses successfully instead of warning.
      bytes = BS.dropEnd 2 (encodeCTags tags)
  parsed <- CTag.parseTagsFileRecovering bytes
  pure $ fmap (\(warnings, recovered) -> (length warnings, recovered)) parsed
    === Right (1, map Right (init tags))


prop_etagsTruncated :: ParserTags -> Property
prop_etagsTruncated input = ioProperty $ do
  let tags = modelETags (nonEmptyTags input)
      bytes = BS.init $ encodeETags tags
  parsed <- ETag.parseTagsFileRecovering bytes
  pure $ fmap (\(warnings, recovered) -> (length warnings, recovered)) parsed
    === Right (1, init tags)


prop_streamTruncated :: ParserTags -> Positive Int -> Property
prop_streamTruncated input chunkSize = ioProperty $ do
  let tags = modelCTags (nonEmptyTags input)
      bytes = BS.dropEnd 2 (encodeCTags tags)
  (warnings, recovered) <- parseStream chunkSize bytes
  pure $ (length warnings, recovered) === (1, init tags)


nonEmptyTags :: ParserTags -> ParserTags
nonEmptyTags (ParserTags tags) = ParserTags (("last", Positive 1) : tags)


parseStream :: Positive Int -> ByteString -> IO ([String], [CTag])
parseStream (Positive size) bytes = do
  warnings <- newIORef []
  tags <- Pipes.toListM $
    tagParserWithWarnings (\err -> modifyIORef' warnings (err :))
      (either (const Nothing) Just <$> CTag.parseTagLine) $
      Pipes.each (chunks bytes)
  errors <- reverse <$> readIORef warnings
  pure (errors, tags)
  where
    chunks bs
      | BS.null bs = [BS.empty]
      | otherwise =
          let (prefix, rest) = BS.splitAt (1 + size `mod` 64) bs
          in BS.empty : prefix : chunks rest
