{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.CTagStream (tests) where

import qualified Data.Attoparsec.ByteString as AB
import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import           Data.IORef (modifyIORef', newIORef, readIORef)
import           Data.List (sort, sortBy)
import           Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified System.FilePath as FilePath

import qualified Pipes
import qualified Pipes.Prelude as Pipes

import           Test.Tasty (TestTree, testGroup)
import           Test.Tasty.QuickCheck

import qualified GhcTags.CTag as CTag
import           GhcTags.Stream
import           GhcTags.Tag
import           GhcTags.Utils (endOfLine, filePathToBytes)

import           Test.Tag.Generators


tests :: TestTree
tests = testGroup "CTag stream"
  [ testProperty "canonical lines are not changed by parsing and formatting" prop_canonicalLine
  , testProperty "combineCTagsStream writes the same file as combineTagsStream" prop_combineCTagsStream
  ]


format :: CTag -> ByteString
format = BSL.toStrict . BB.toLazyByteString . CTag.formatTag


-- | A tag which is written as a canonical line.
--
newtype CanonicalTag = CanonicalTag CTag
  deriving (Eq, Show)

instance Arbitrary CanonicalTag where
    arbitrary = fmap (CanonicalTag . fixCanonicalTag) $
          Tag
      <$> (TagName <$> genTextNonEmpty)
      <*> genTagKind SingCTag
      <*> (makeTagFilePath . Text.intercalate "/" <$> resize 3 (listOf1 genTextNonEmpty))
      <*> (TagLine . getPositive <$> arbitrary)
      <*> pure NoTagDefinition
      <*> (TagFields <$> listOf genField)
    shrink (CanonicalTag tag) =
      filter (/= CanonicalTag tag) $ map (CanonicalTag . fixCanonicalTag) (shrinkTag tag)


-- | The name is not one of a header, and the path is normalised.
--
fixCanonicalTag :: CTag -> CTag
fixCanonicalTag tag@Tag { tagName = TagName name, tagFilePath } =
    tag { tagName     = TagName (if "!_" `Text.isPrefixOf` name then Text.drop 1 name else name)
        , tagFilePath = makeTagFilePath (fixPath (tagFilePathText tagFilePath))
        }
  where
    fixPath = Text.pack
            . FilePath.joinPath
            . map (Text.unpack . fixDirectory . Text.filter (/= ':'))
            . Text.split (`elem` ['/', '\\'])

    -- "a" does not shrink any further, otherwise shrinking might not terminate
    fixDirectory dir
      | dir `elem` ["", "."] = "a"
      | otherwise            = dir


prop_canonicalLine :: CanonicalTag -> Property
prop_canonicalLine (CanonicalTag tag) =
             CTag.canonicalLine line
         === Just CTag.CanonicalLine
               { CTag.canonicalName = Text.encodeUtf8 (getTagName (tagName tag))
               , CTag.canonicalPath = filePathToBytes (getTagFilePath (tagFilePath tag))
               }
    .&&. case AB.parseOnly (CTag.parseTagLine <* AB.endOfInput) line of
           Right (Right tag') -> format tag' === line
           result             -> counterexample (show result) False
  where
    line = format tag


-- | A line of a tags file with its end.  It might be a header or malformed.
--
newtype Line = Line { getLine_ :: ByteString }
  deriving (Eq, Ord, Show)

instance Arbitrary Line where
    arbitrary = Line <$> frequency
        [ (2, format <$> genTag)
        , (1, genOtherLine)
        ]
      where
        -- | A tag which is written as a canonical line.  There are only a few names and
        -- paths, so that they are repeated.
        --
        genTag :: Gen CTag
        genTag = do
          CanonicalTag tag <- resize 5 arbitrary
          name <- elements ["a", "b", "foo", "\x3BB"]
          path <- arbitrary
          pure tag { tagName     = TagName name
                   , tagFilePath = makeTagFilePath (Text.decodeUtf8 (modulePathBytes path))
                   }


        -- | A line which 'CTag.formatTag' does not write: one part of a canonical line is
        -- replaced.  Most of these lines are not canonical, some are malformed.
        --
        genOtherLine :: Gen ByteString
        genOtherLine = do
            parts <- BSC.split '\t' . BS.dropEnd (length endOfLine) . format <$> genTag
            let replace n part = BS.intercalate "\t" (take n parts ++ [part] ++ drop (n + 1) parts)
            oneof
              [ (<> eol) . replace 0 <$> elements names
              , (<> eol) . replace 1 <$> elements paths
              , (<> eol) . replace 2 <$> elements addresses
              , (<> eol) . replace 3 <$> elements kinds
              , pure (replace 4 "no colon" <> eol)
              , pure (BS.intercalate "\t" parts <> otherEol)
              ]
          where
            names     = ["", "!_x", "!_TAG_FILE_SORTED", "\xE9", "b\ra"]
            paths     = [ "", ".", "./M.hs", "src//M.hs", "src/./M.hs", "src/", "src\\M.hs"
                        , "C:\\M.hs", "caf\xE9.hs" ]
            addresses = [ "", "1", "1;", ";\"", "012;\"", "99999999999999999999;\"", "12abc;\""
                        , "1;/x/;\"", "/^foo$/;\"", "?foo?;\"", "/^a;\"b$/;\"" ]
            kinds     = ["", ":", "xy", "\xCE\xBB", "kind:", "kind:f", "kind:xy"]
            eol       = BSC.pack endOfLine
            otherEol  = if eol == "\n" then "\r\n" else "\n"

    shrink (Line line) =
      [ shrunk
      | bytes <- shrinkList (const []) (BS.unpack line)
      , let shrunk = Line (fixLine (BS.pack bytes))
      , shrunk /= Line line
      ]


-- | Only the last byte is a new line.
--
fixLine :: ByteString -> ByteString
fixLine line = BSC.filter (/= '\n') line <> "\n"


newtype ModulePath = ModulePath FilePath
  deriving (Eq, Show)

instance Arbitrary ModulePath where
    arbitrary = ModulePath . FilePath.joinPath
            <$> elements [["M.hs"], ["src", "M.hs"], ["src", "A", "M.hs"]]
    shrink path =
      [ ModulePath "M.hs" | path /= ModulePath "M.hs" ]


modulePathBytes :: ModulePath -> ByteString
modulePathBytes (ModulePath path) = BSC.pack path


-- | New tags of a module.  Some of them can point to other files, because of @LINE@
-- pragmas or @CPP@.
--
data NewTag = NewTag Line (Maybe ModulePath)
  deriving (Eq, Show)

instance Arbitrary NewTag where
    arbitrary = NewTag <$> arbitrary <*> frequency [(4, pure Nothing), (1, Just <$> arbitrary)]
    shrink (NewTag line path) = [ NewTag line' path  | line' <- shrink line ]
                             ++ [ NewTag line  path' | path' <- shrink path ]


newTag :: ModulePath -> NewTag -> [CTag]
newTag modulePath (NewTag (Line line) otherPath) =
    [ tag { tagFilePath }
    | Right (Right tag) <-
        pure $ AB.parseOnly (CTag.parseTagLine <* AB.endOfInput) line
    , let tagFilePath =
            makeTagFilePath (Text.decodeUtf8 (modulePathBytes path))
    ]
  where
    path = fromMaybe modulePath otherPath


-- | A tags file: it might not end with a new line, and is read in chunks.
--
data TagsFile = TagsFile
  { fileLines     :: [Line]
  , fileTruncated :: Bool
  , chunkSize     :: Positive Int
  }
  deriving Show

instance Arbitrary TagsFile where
    arbitrary = TagsFile <$> (sort <$> arbitrary)
                         <*> frequency [(4, pure False), (1, pure True)]
                         <*> (Positive <$> choose (1, 200))
    shrink (TagsFile ls truncated size) =
      [ TagsFile (sort ls') truncated' size'
      | (ls', truncated', size') <- shrink (ls, truncated, size)
      ]


fileChunks :: TagsFile -> [ByteString]
fileChunks TagsFile { fileLines, fileTruncated, chunkSize = Positive size } =
    chunks . (if fileTruncated then BS.dropEnd 1 else id) . BS.concat $ map getLine_ fileLines
  where
    chunks bytes
      | BS.null bytes = []
      | otherwise     = let (chunk, rest) = BS.splitAt size bytes
                        in chunk : chunks rest


prop_combineCTagsStream :: ModulePath -> [NewTag] -> TagsFile -> Property
prop_combineCTagsStream modulePath newTags file =
      checkCoverage
    $ cover 40 (any (`elem` map tagName new) oldNames) "new tags with names of old ones"
    $ ioProperty $ do
        expected <- run $ \report ->
          Pipes.for
            (combineTagsStream CTag.compareTags path new $
              tagParserWithWarnings report (either (const Nothing) Just <$> CTag.parseTagLine) input)
            (Pipes.yield . format)
        actual   <- run $ \report ->
          combineCTagsStream report path new input
        pure (actual === expected)
  where
    new      = sortBy CTag.compareTags (concatMap (newTag modulePath) newTags)
    path     = getTagFilePath (makeTagFilePath (Text.decodeUtf8 (modulePathBytes modulePath)))
    oldNames = [ TagName (Text.decodeUtf8 name)
               | Line line <- fileLines file
               , Just (CTag.CanonicalLine name _) <- [CTag.canonicalLine line]
               ]

    input :: Pipes.Producer ByteString IO ()
    input = Pipes.each (fileChunks file)

    -- warnings and the written file
    run :: ((String -> IO ()) -> Pipes.Producer ByteString IO ()) -> IO ([String], ByteString)
    run combine = do
      warnings <- newIORef []
      output   <- Pipes.toListM (combine (\warning -> modifyIORef' warnings (warning :)))
      (,) <$> readIORef warnings <*> pure (BS.concat output)
