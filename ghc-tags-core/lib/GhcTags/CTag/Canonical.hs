{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Recognise lines of a ctags file which can be copied without parsing them.
--
module GhcTags.CTag.Canonical
  ( CanonicalLine (..)
  , canonicalLine
  ) where

import           Control.Monad (guard)
import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import           Data.Char (isAscii, isDigit)

import qualified GhcTags.Utils as Utils


-- | A line which 'GhcTags.CTag.Formatter.formatTag' writes for the tag which
-- 'GhcTags.CTag.Parser.parseTag' reads from it.
--
data CanonicalLine = CanonicalLine
  { canonicalName :: !ByteString
    -- ^ tag name, encoded in UTF-8.  They have the same order as tag names.
  , canonicalPath :: !ByteString
    -- ^ file path, as in 'Utils.filePathToBytes'
  }
  deriving (Eq, Show)


-- | Check if a line, including its end, is canonical.  It is much faster than
-- parsing.
--
-- It returns 'Nothing' for lines which need to be parsed: headers, malformed lines,
-- and lines which would be written in a different way.  Some canonical lines are
-- not recognised, e.g. if the address is not a line number.
--
canonicalLine :: ByteString -> Maybe CanonicalLine
canonicalLine bytes = do
    line <- BS.stripSuffix eol bytes
    guard $ BSC.all Utils.notNewLine line
         && not ("!_" `BS.isPrefixOf` line)
         && BS.isValidUtf8 line
    (name, afterName) <- field line
    (path, afterPath) <- field afterName
    guard (isNormalisedPath path)
    let (lineNo, afterLineNo) = BSC.span isDigit afterPath
    guard (isCanonicalNumber lineNo)
    fields <- BS.stripPrefix ";\"" afterLineNo
    guard (areCanonicalFields fields)
    pure CanonicalLine { canonicalName = name, canonicalPath = path }
  where
    -- up to a tab, and the rest after it
    field :: ByteString -> Maybe (ByteString, ByteString)
    field bs = do
      i <- BSC.elemIndex '\t' bs
      pure (BS.take i bs, BS.drop (i + 1) bs)

    eol = BSC.pack Utils.endOfLine


-- | No leading zeros, and small enough for an 'Int'.
--
isCanonicalNumber :: ByteString -> Bool
isCanonicalNumber bs =
       bs == "0"
    || not (BS.null bs) && BSC.head bs /= '0' && BS.length bs <= 18


-- | The path is not changed by 'System.OsPath.normalise'.
--
isNormalisedPath :: ByteString -> Bool
isNormalisedPath path =
    case BSC.split separator path of
      []                 -> False
      "" : dirs@(_ : _)  -> absolute && all isNormal dirs
      dirs               -> all isNormal dirs
  where
    isNormal dir = not (BS.null dir) && dir /= "."

#if defined(mingw32_HOST_OS)
         -- another separator or a drive letter
         && BSC.all (\c -> c /= '/' && c /= ':') dir
    separator = '\\'
    absolute  = False
#else
    separator = '/'
    absolute  = True
#endif


-- | Check what follows the address: a kind and fields, each after a tab.
--
-- An ASCII kind is written as a single letter, other ones as a field.
--
areCanonicalFields :: ByteString -> Bool
areCanonicalFields bs =
    case BSC.split '\t' bs of
      []                -> True
      [""]              -> True
      "" : kind : fields -> isCanonicalKind kind && all isField fields
      _                 -> False
  where
    isField = BSC.elem ':'

    isCanonicalKind kind =
      case BS.stripPrefix "kind:" kind of
        Just char -> not (BS.length char == 1)
        Nothing   -> isField kind
                  || BS.length kind == 1 && BSC.all isAscii kind
