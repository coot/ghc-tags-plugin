{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
-- 'System.OsString.Internal.Types' is deprecated in @filepath-1.4@ in favour of
-- the one from @os-string@, which has a different type than its 'OsPath'
{-# OPTIONS_GHC -Wno-deprecations #-}

module GhcTags.Utils
  ( endOfLine
  , notNewLine
  , parseLine
  , decodeText
    -- * File paths
  , filePathFromBytes
  , filePathToBytes
  ) where

import           Control.Applicative ((<|>), optional)
import           Data.Attoparsec.ByteString (Parser)
import qualified Data.Attoparsec.ByteString as AB
import qualified Data.Attoparsec.ByteString.Char8 as AChar
import           Data.ByteString (ByteString)
import           Data.Either (fromRight)
import           Data.Functor (($>))
import           Data.Text (Text)
import qualified Data.Text.Encoding as Text
import           System.OsPath (OsPath)
#if defined(mingw32_HOST_OS)
import qualified Data.Text as Text
import           Control.Exception (displayException)
import qualified System.OsPath as OsPath
import qualified System.OsPath.Encoding as OsPath (utf16le_b)
import           System.IO (utf8)
#else
import qualified Data.ByteString.Short as SBS
import           System.OsString.Internal.Types (OsString (..), PosixString (..))
#endif


-- | Frame one physical line before parsing it, so a malformed record cannot
-- consume part of the following record. A final unterminated line is passed
-- to the record parser too. Fail only at the end of the input.
parseLine :: Parser a -> Parser (Either String a)
parseLine parser = do
    _ <- AChar.peekChar'
    (line, ()) <- AB.match $
      AChar.takeWhile notNewLine *>
        (     (    AChar.char '\r'
                *> optional (AChar.char '\n')
              ) $> ()
          <|> AChar.char '\n' $> ()
          <|> AB.endOfInput
        )
    pure $ case AB.parseOnly (parser <* AB.endOfInput) line of
      Left err    -> Left $ "skipped malformed line \"" ++ take 200 (show line) ++ "\": " ++ err
      Right value -> Right value

-- | Decode UTF-8, or Latin-1 if it is not valid UTF-8.  Tags files contain names
-- and lines from source files, but usually don't tell their encoding.
--
decodeText :: ByteString -> Text
decodeText bytes = fromRight (Text.decodeLatin1 bytes) (Text.decodeUtf8' bytes)


-- | A path from its bytes in a tags file.  On POSIX a path is a sequence of
-- bytes, so they are not decoded.  On Windows it is decoded with 'decodeText'.
--
filePathFromBytes :: ByteString -> OsPath

-- | Bytes of a path in a tags file: the inverse of 'filePathFromBytes'.  On
-- Windows the path is encoded in UTF-8.
--
filePathToBytes :: OsPath -> ByteString

#if defined(mingw32_HOST_OS)
filePathFromBytes =
      -- 'Text' has no surrogates, so it can always be encoded
      either (error . displayException) id
    . OsPath.encodeUtf
    . Text.unpack
    . decodeText

filePathToBytes =
      Text.encodeUtf8
    . Text.pack
      -- unlike 'OsPath.decodeUtf', 'utf16le_b' accepts lone surrogates, which
      -- Windows allows in paths; 'Text.pack' replaces them with U+FFFD
    . either (error . displayException) id
    . OsPath.decodeWith utf8 OsPath.utf16le_b
#else
filePathFromBytes = OsString . PosixString . SBS.toShort

filePathToBytes = SBS.fromShort . getPosixString . getOsString
#endif


-- | Platform dependent eol:
--
-- * Windows        "CRNL"
-- * Linux & Darwin "NL"
--
endOfLine :: String
#if defined(mingw32_HOST_OS)
endOfLine = "\r\n"
#else
endOfLine = "\n"
#endif


notNewLine :: Char -> Bool
notNewLine = \x -> x /= '\n' && x /= '\r'
