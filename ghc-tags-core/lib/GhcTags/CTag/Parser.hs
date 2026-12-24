{-# LANGUAGE GADTs               #-}
{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Parser combinators for vim style tags (ctags)
--
module GhcTags.CTag.Parser
  ( parseTagsFile
  , parseTagsFileRecovering
  , parseTagsFileMap
  , parseTagLine
  -- * parse a ctag
  , parseTag
  -- * parse a pseudo-ctag
  , parseHeader
  ) where

import           Control.Arrow ((***))
import           Control.Applicative (many, optional, (<|>))
import           Control.DeepSeq (NFData)
import           Control.Monad (guard, mfilter)
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BSC
import           Data.Attoparsec.ByteString  (Parser, (<?>))
import qualified Data.Attoparsec.ByteString  as AB
import qualified Data.Attoparsec.ByteString.Char8  as AChar
import           Data.Attoparsec.Combinator (lookAhead)
import           Data.Either (partitionEithers)
import           Data.Functor (void, ($>))
import           Data.Function (on)
import qualified Data.Map.Strict as Map
import           Data.Text          (Text)
import qualified Data.Text          as Text
import qualified Data.Text.Encoding as Text

import           GhcTags.Tag
import qualified GhcTags.Utils as Utils
import           GhcTags.CTag.Header
import           GhcTags.CTag.Utils


-- | Parser for a 'CTag' from a single text line.
--
parseTag :: Parser CTag
parseTag =
      (\tagName tagFilePath tagAddr (tagKind, tagFields)
        -> Tag { tagName
               , tagFilePath
               , tagAddr
               , tagKind
               , tagFields
               , tagDefinition = NoTagDefinition
               })
    <$> parseTagName
    <*  separator

    <*> parseTagFileName
    <*  separator

    -- includes an optional ';"' separator
    <*> parseTagAddress

    <*> (  -- kind field followed by list of fields or end of line, e.g.
           -- '(TagField, CTagFields)'.
              ((,) <$> ( separator *> parseKindField )
                   <*> ( separator *> parseFields <* endOfLine
                         <|>
                         endOfLine $> mempty)
                       )

          -- list of fields (kind field might be later, but don't check it, we
          -- always format it as the first field) or end of line.
          <|> curry id NoKind
                <$> ( separator *> parseFields <* endOfLine
                      <|>
                      endOfLine $> mempty
                    )

          -- kind encoded as a single letter, followed by a list
          -- of fields or end of line.
          <|> curry (charToTagKind *** id)
                  <$> ( separator *> AChar.satisfy notTabOrNewLine )
                  <*> ( separator *> parseFields <* endOfLine
                        <|>
                        endOfLine $> mempty
                      )
          <|> endOfLine $> (NoKind, mempty)
        )

  where
    separator :: Parser Char
    separator = AChar.char '\t'

    -- a malformed header is not a tag
    parseTagName :: Parser TagName
    parseTagName = TagName . Text.decodeUtf8
                    <$> mfilter (not . BSC.isPrefixOf "!_TAG_")
                                (AChar.takeWhile notTabOrNewLine)
                    <?> "parsing tag name failed"

    parseTagFileName :: Parser TagFilePath
    parseTagFileName =
          TagFilePath . Text.decodeUtf8
                      . rawFilePathToBS
                      . normaliseRawFilePath
                      . rawFilePathFromBS
      <$> AChar.takeWhile notTabOrNewLine

    -- Go until either the ';"' separator or eol.  A search pattern can contain
    -- ';"' too, but the separator is followed by a tab or eol.
    parseExCommand :: Parser ExCommand
    parseExCommand = do
        -- the command cannot be missing
        guard . Utils.notNewLine =<< AChar.peekChar'
        ExCommand . Text.decodeUtf8 . fst <$> AB.match go
      where
        go, end :: Parser ()
        go = do
          AChar.skipWhile (\c -> c /= ';' && Utils.notNewLine c)
          lookAhead end <|> AChar.char ';' *> go

        end = endOfLine
          <|> AB.string ";\"" *> (void separator <|> endOfLine)

    -- We only parse `TagLine` or `TagCommand`.  The end of line is not consumed.
    parseTagAddress :: Parser CTagAddress
    parseTagAddress =
          TagLine <$> AChar.decimal <* (void (AB.string ";\"") <|> lookAhead endOfLine)
      <|>
          TagCommand <$> parseExCommand <* optional (AB.string ";\"")

    parseKindField :: Parser TagKind
    parseKindField = do
      x <-
        Text.decodeUtf8
          <$> (AB.string "kind:" *> AChar.takeWhile notTabOrNewLine)
      guard (Text.length x == 1)
      pure $ charToTagKind (Text.head x)

    parseFields :: Parser CTagFields
    parseFields = TagFields <$> AChar.sepBy parseField separator


parseField :: Parser TagField
parseField =
         on TagField Text.decodeUtf8
     <$> AChar.takeWhile (\x -> x /= ':' && notTabOrNewLine x)
     <*  AChar.char ':'
     <*> AChar.takeWhile notTabOrNewLine


-- | A vim-style tag file parser.
--
parseTags :: Parser [Either Header CTag]
parseTags = many parseTagLine <* AB.endOfInput


-- | Parse either a header line ot a 'CTag'.
--
parseTagLine :: Parser (Either Header CTag)
parseTagLine =
    AChar.eitherP
      (parseHeader <?> "failed parsing header")
      (parseTag    <?> "failed parsing tag")


parseHeader :: Parser Header
parseHeader = do
    e <- AB.string "!_TAG_" $> False
         <|>
         AB.string "!_" $> True
    if e then flip parsePseudoTagArgs (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
            . PseudoTag
            . Text.decodeUtf8
        =<< AChar.takeWhile (\x -> notTabOrNewLine x && x /= '!')
         else do
      headerType <-
            AB.string "FILE_ENCODING"     $> SomeHeaderType FileEncoding
        <|> AB.string "FILE_FORMAT"       $> SomeHeaderType FileFormat
        <|> AB.string "FILE_SORTED"       $> SomeHeaderType FileSorted
        <|> AB.string "OUTPUT_MODE"       $> SomeHeaderType OutputMode
        <|> AB.string "KIND_DESCRIPTION"  $> SomeHeaderType KindDescription
        <|> AB.string "KIND_SEPARATOR"    $> SomeHeaderType KindSeparator
        <|> AB.string "PROGRAM_AUTHOR"    $> SomeHeaderType ProgramAuthor
        <|> AB.string "PROGRAM_NAME"      $> SomeHeaderType ProgramName
        <|> AB.string "PROGRAM_URL"       $> SomeHeaderType ProgramUrl
        <|> AB.string "PROGRAM_VERSION"   $> SomeHeaderType ProgramVersion
        <|> AB.string "EXTRA_DESCRIPTION" $> SomeHeaderType ExtraDescription
        <|> AB.string "FIELD_DESCRIPTION" $> SomeHeaderType FieldDescription
      case headerType of
        SomeHeaderType ht@FileEncoding ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@FileFormat ->
            parsePseudoTagArgs ht AChar.decimal
        SomeHeaderType ht@FileSorted ->
            parsePseudoTagArgs ht AChar.decimal
        SomeHeaderType ht@OutputMode ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@KindDescription ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@KindSeparator ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@ProgramAuthor ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@ProgramName ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@ProgramUrl ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@ProgramVersion ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@ExtraDescription ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType ht@FieldDescription ->
            parsePseudoTagArgs ht (Text.decodeUtf8 <$> AChar.takeWhile notTabOrNewLine)
        SomeHeaderType PseudoTag {} ->
            error "parseHeader: impossible happened"

  where
    parsePseudoTagArgs :: NFData ty
                       => Show ty
                       => HeaderType ty
                       -> Parser ty
                       -> Parser Header
    parsePseudoTagArgs ht parseArg =
              Header ht
          <$> ( (Just . Text.decodeUtf8 <$> (AChar.char '!' *> AChar.takeWhile notTabOrNewLine))
                <|> pure Nothing
              )
          <*> (AChar.char '\t' *> parseArg)
          <*> (AChar.char '\t' *> parseComment)

    parseComment :: Parser Text
    parseComment = do
      _ <- AChar.char '/'
      comment <- AChar.takeWhile Utils.notNewLine
      case BSC.unsnoc comment of
        Just (body, '/') -> Text.decodeUtf8 body <$ endOfLine
        _ -> fail "missing closing slash in header comment"



-- | Parse a vim-style tag file.
--
parseTagsFile :: ByteString
              -> IO (Either String [Either Header CTag])
parseTagsFile =
      fmap AChar.eitherResult
    . AChar.parseWith (pure mempty) parseTags


-- | Recover all valid headers and tags, reporting malformed lines separately.
-- Unlike 'parseTagsFile', a damaged record does not discard later records.
parseTagsFileRecovering :: ByteString
                        -> IO (Either String ([String], [Either Header CTag]))
parseTagsFileRecovering =
      fmap (fmap partitionEithers . AB.eitherResult)
    . AB.parseWith
        (pure mempty)
        (many (Utils.parseLine parseTagLine) <* AB.endOfInput)



-- | Parse a vim-style tag file.
--
parseTagsFileMap :: ByteString
                 -> IO (Either String ([Header], CTagMap))
parseTagsFileMap =
    fmap (fmap f) . parseTagsFile
  where
    f :: [Either Header CTag] -> ([Header], CTagMap)
    f as = case partitionEithers as of
      (headers, tags) ->
        (headers, Map.fromListWith (++) [(tagFilePath tag, [tag]) | tag <- tags])

--
-- Utils
--


-- | Unlike 'AChar.endOfLine', it also matches for a single '\r' characters (which
-- marks end of lines on darwin).
--
endOfLine :: Parser ()
endOfLine = AB.string "\r\n" $> ()
        <|> AChar.char '\r' $> ()
        <|> AChar.char '\n' $> ()


notTabOrNewLine :: Char -> Bool
notTabOrNewLine = \x -> x /= '\t' && Utils.notNewLine x
