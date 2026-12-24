{-# LANGUAGE CPP                 #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving  #-}

-- ghc-8.8.4 requires -Wno-redundant-constraints
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module GhcTags.Tag
  ( -- * Tag
    TAG_KIND (..)
  , SingTagKind (..)
  , Tag (..)
  , ETag
  , CTag
  , ETagMap
  , CTagMap
    -- ** Tag fields
  , TagName (..)
  , TagFilePath (..)
  , ExCommand (..)
  , TagAddress (..)
  , CTagAddress
  , ETagAddress
  , TagKind (..)
  , CTagKind
  , ETagKind
  , TagDefinition (..)
  , TagFields (..)
  , CTagFields
  , ETagFields
  , TagField (..)
    -- ** Ordering and combining tags
  , compareTags
  , combineTags
  , filterSameLocationTags
  , prepareTags
  , addQualifiedTags
    -- ** File paths
  , RawFilePath
  , rawFilePathToBS
  , rawFilePathFromBS
  , normaliseRawFilePath
  , makeRelativeRawFilePath
  , (</>)
  -- * Create 'Tag' from a 'GhcTag'
  , ghcTagToTag
  ) where

import           Control.DeepSeq
import           Data.Containers.ListUtils (nubOrd)
import qualified Data.ByteString as BS
#if __GLASGOW_HASKELL__ >= 906
import qualified Data.ByteString.Char8 as BS.Char8
#endif
import           Data.Function (on)
import           Data.List (groupBy, sortBy)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import           Data.Text   (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
#if __GLASGOW_HASKELL__ >= 906
import           System.OsPath (OsPath)
import qualified System.OsPath as OsPath
import           System.IO.Unsafe (unsafePerformIO)
#else
import           System.FilePath.ByteString (RawFilePath)
import qualified System.FilePath.ByteString as FilePath.BS
#endif

-- GHC imports
#if   MIN_VERSION_GHC(9,0)
import           GHC.Driver.Session (DynFlags)
#else
import           DynFlags           (DynFlags (pprUserLength))
#endif
#if   MIN_VERSION_GHC(9,0)
import           GHC.Data.FastString (bytesFS)
#else
import           FastString          (bytesFS)
#endif

#if   MIN_VERSION_GHC(9,0)
import           GHC.Types.SrcLoc
                              ( SrcSpan (..)
                              , srcSpanFile
                              , srcSpanStartLine
                              , srcSpanStartCol
                              )
#else
import           SrcLoc       ( SrcSpan (..)
                              , srcSpanFile
                              , srcSpanStartLine
                              , srcSpanStartCol
                              )
#endif

import           GhcTags.Ghc  ( FamilyBinder (..)
                              , GhcTag (..)
                              , GhcTagKind (..)
                              )
#if   MIN_VERSION_GHC(9,0)
import qualified GHC.Utils.Outputable as Out
#else
import qualified Outputable as Out
#endif


#if MIN_VERSION_GHC(9,6)
type RawFilePath = OsPath
#endif

rawFilePathToBS :: RawFilePath -> BS.ByteString
#if MIN_VERSION_GHC(9,6)
rawFilePathToBS = \a -> unsafePerformIO $ BS.Char8.pack <$> OsPath.decodeFS a 
#else
rawFilePathToBS = id
#endif

rawFilePathFromBS :: BS.ByteString -> RawFilePath
#if MIN_VERSION_GHC(9,6)
rawFilePathFromBS = unsafePerformIO . OsPath.encodeFS . BS.Char8.unpack
#else
rawFilePathFromBS = id
#endif

normaliseRawFilePath :: RawFilePath -> RawFilePath
#if MIN_VERSION_GHC(9,6)
normaliseRawFilePath = OsPath.normalise
#else
normaliseRawFilePath = FilePath.BS.normalise
#endif

makeRelativeRawFilePath :: RawFilePath -> RawFilePath -> RawFilePath
#if MIN_VERSION_GHC(9,6)
makeRelativeRawFilePath = OsPath.makeRelative
#else
makeRelativeRawFilePath = FilePath.BS.makeRelative
#endif

(</>) :: RawFilePath -> RawFilePath -> RawFilePath
#if MIN_VERSION_GHC(9,6)
(</>) = (OsPath.</>)
#else
(</>) = (FilePath.BS.</>)
#endif

--
-- Tag
--

-- | Promoted data type used to distinguish 'CTAG's from 'ETAG's.
--
data TAG_KIND = CTAG | ETAG
  deriving Show
  --  `ghc-tags` is using it at term level.


-- | Singletons for promoted types.
--
data SingTagKind (tk :: TAG_KIND) where
    SingCTag :: SingTagKind CTAG
    SingETag :: SingTagKind ETAG


-- | A tag name.
--
newtype TagName = TagName { getTagName :: Text }
  deriving (Eq, Ord, Show)

instance NFData TagName where
  rnf = rnf . getTagName

-- | When we parse a `tags` file we can either find no kind or recognize the
-- kind of GhcTagKind or we store the found character kind.  This allows us to
-- preserve information from parsed tags files which were not created by
-- `ghc-tags-plugin'
--
-- * 'TkTerm' - @`@
-- * 'TkFunction' - @λ@
-- * 'TkTypeConstructor' - @Λ@
-- * 'TkDataConstructor' - @c@
-- * 'TkGADTConstructor' - @g@
-- * 'TkRecordField' - @r@
-- * 'TkTypeSynonym' - @≡@
-- * 'TkTypeSignature' - @⊢@
-- * 'TkPatternSynonym' - @p@
-- * 'TkTypeClass' - @C@
-- * 'TkTypeClassMember' - @m@
-- * 'TkTypeClassInstance' - @i@
-- * 'TkTypeClassInstanceMember' - @i@
-- * 'TkTypeFamily' - @f@
-- * 'TkTypeFamilyInstance' - @F@
-- * 'TkDataTypeFamily' - @d@
-- * 'TkDataTypeFamilyInstance' - @D@
-- * 'TkForeignImport' - @I@
-- * 'TkForeignExport' - @E@
-- * 'TkRule' - @R@
-- * 'TkPatternMatch' - @P@
--
data TagKind where
    TkModule                  :: TagKind
    TkFunction                :: TagKind
    TkTerm                    :: TagKind
    TkTypeConstructor         :: TagKind
    TkDataConstructor         :: TagKind
    TkGADTConstructor         :: TagKind
    TkRecordField             :: TagKind
    TkTypeSynonym             :: TagKind
    TkTypeSignature           :: TagKind
    TkPatternSynonym          :: TagKind
    TkTypeClass               :: TagKind
    TkTypeClassMember         :: TagKind
    TkTypeClassInstance       :: TagKind
    TkTypeClassInstanceMember :: TagKind
    TkTypeFamily              :: TagKind
    TkTypeFamilyInstance      :: TagKind
    TkDataTypeFamily          :: TagKind
    TkDataTypeFamilyInstance  :: TagKind
    TkForeignImport           :: TagKind
    TkForeignExport           :: TagKind
    TkRule                    :: TagKind
    TkPatternMatch            :: TagKind
    CharKind                  :: !Char -> TagKind
    NoKind                    :: TagKind

type CTagKind = TagKind
{-# DEPRECATED CTagKind "Use TagKind" #-}
type ETagKind = TagKind
{-# DEPRECATED ETagKind "Use TagKind" #-}

deriving instance Eq   TagKind
deriving instance Ord  TagKind
deriving instance Show TagKind
instance NFData TagKind where
  rnf x = x `seq` ()


newtype ExCommand = ExCommand { getExCommand :: Text }
  deriving (Eq, Ord, Show)


-- | Tag address, either from a parsed file or from Haskell's AST>
--
data TagAddress (tk :: TAG_KIND) where
      -- | Precise address: line and column.  This is what we infer from @GHC@
      -- AST.
      --
      -- The two arguments are line number and either column number or offset
      -- from the beginning of the file.
      --
      TagLineCol :: !Int -> !Int -> TagAddress tk

      -- | ctags can only use range ex-commands as an address (or a sequence of
      -- them separated by `;`). We parse line number specifically, since they
      -- are useful for ordering tags.
      --
      TagLine :: !Int -> TagAddress tk

      -- | A tag address can be just an ex command.
      --
      TagCommand :: !ExCommand -> TagAddress CTAG

      -- | etags file format allows to discard the address
      --
      NoAddress :: TagAddress ETAG


-- | 'CTag' addresses.
--
type CTagAddress = TagAddress CTAG

-- | 'ETag' addresses.
--
type ETagAddress = TagAddress ETAG


deriving instance Eq   (TagAddress tk)
-- We use a custom Ord instance so `TagLineCol` and `TagLine` are sorted based
-- on line numbers, rather than by constructor.
instance Ord  (TagAddress tk) where
    compare (TagLineCol l c) (TagLineCol l' c')
                                           = l `compare` l'
                                          <> c `compare` c'
    compare (TagLineCol l _) (TagLine l')  | l == l'
                                           = LT
                                           | otherwise
                                           = l `compare` l'
    compare (TagLine l) (TagLineCol l' _)  | l == l'
                                           = GT
                                           | otherwise
                                           = l `compare` l'
    compare (TagLine l) (TagLine l')       = l `compare` l'
    compare (TagCommand c) (TagCommand c') = c `compare` c'
    compare TagCommand{} _                 = LT
    compare _ TagCommand{}                 = GT
    compare NoAddress{} NoAddress{}        = EQ
    compare NoAddress{} _                  = GT
    compare _ NoAddress{}                  = LT
deriving instance Show (TagAddress tk)
instance NFData (TagAddress tt) where
  rnf x = x `seq` ()


-- | Emacs tags specific field.
--
data TagDefinition (tk :: TAG_KIND) where
      TagDefinition   :: !Text -> TagDefinition ETAG
      NoTagDefinition :: TagDefinition tk

deriving instance Show (TagDefinition tk)
deriving instance Eq   (TagDefinition tk)
deriving instance Ord  (TagDefinition tk)
instance NFData (TagDefinition tt) where
  rnf x = x `seq` ()

-- | Unit of data associated with a tag.  Vim natively supports `file:` and
-- `kind:` tags but it can display any other tags too.
--
data TagField = TagField {
      fieldName  :: Text,
      fieldValue :: Text
    }
  deriving (Eq, Ord, Show)

instance NFData TagField where
    rnf TagField { fieldName, fieldValue } =
         rnf fieldName `seq` rnf fieldValue


-- | File field; tags which contain 'fileField' are called static (aka static
-- in @C@), such tags are only visible in the current file)
--
fileField :: TagField
fileField = TagField { fieldName = "file", fieldValue = "" }


-- | Ctags specific list of 'TagField's.
--
data TagFields (tk :: TAG_KIND) where
    NoTagFields :: TagFields ETAG

    TagFields   :: ![TagField]
                -> TagFields CTAG

deriving instance Show (TagFields tk)
deriving instance Eq   (TagFields tk)
deriving instance Ord  (TagFields tk)

-- | Left biased semigroup.
--
instance Semigroup (TagFields tk) where
    NoTagFields  <> NoTagFields  = NoTagFields
    TagFields as <> TagFields bs = TagFields
                                 . map (uncurry TagField)
                                 . Map.toList
                                 $ Map.fromList [(fieldName f, fieldValue f) | f <- as]
                                   <>
                                   Map.fromList [(fieldName f, fieldValue f) | f <- bs]

instance Monoid (TagFields CTAG) where
    mempty = TagFields mempty
instance Monoid (TagFields ETAG) where
    mempty = NoTagFields
instance NFData (TagFields tk) where
    rnf NoTagFields    = ()
    rnf (TagFields as) = rnf as

type CTagFields = TagFields CTAG
type ETagFields = TagFields ETAG

newtype TagFilePath = TagFilePath { getRawFilePath :: Text }
  deriving (Ord, Show)

instance Eq TagFilePath where
    (TagFilePath a) == (TagFilePath b) = a == b

instance NFData TagFilePath where
  rnf = rnf . getRawFilePath

-- | Tag record.  For either ctags or etags formats.  It is either filled with
-- information parsed from a tags file or from *GHC* ast.
--
data Tag (tk :: TAG_KIND) = Tag
  { tagName       :: !TagName
    -- ^ name of the tag, Eq, Ord)
  , tagKind       :: !TagKind
    -- ^ ctags specific field, which classifies tags
  , tagFilePath   :: !TagFilePath
    -- ^ source file path; it might not be normalised.
  , tagAddr       :: !(TagAddress tk)
    -- ^ address in source file
  , tagDefinition :: !(TagDefinition tk)
    -- ^ etags specific field; only tags read from emacs tags file contain this
    -- field.
  , tagFields     :: !(TagFields tk)
    -- ^ ctags specific field
  }
  deriving (Show, Ord)

instance Eq (Tag tk) where
    t0 == t1 = on (==) tagName t0 t1
            && on (==) tagKind t0 t1
            && on (==) tagFilePath t0 t1
            && on (==) tagAddr t0 t1
            && on (==) tagDefinition t0 t1
            && on (==) tagFields t0 t1

instance NFData (Tag tt) where
  rnf Tag {..} = rnf tagName
           `seq` rnf tagKind
           `seq` rnf tagAddr
           `seq` rnf tagDefinition
           `seq` rnf tagFields


type CTag = Tag CTAG
type ETag = Tag ETAG

type TagMap tt = Map TagFilePath [Tag tt]
type CTagMap = TagMap CTAG
type ETagMap = TagMap ETAG


-- | Total order relation on 'Tag' elements.
--
-- It sorts type classes / type families ('TkTypeClass', 'TkTypeFamily',
-- 'TkDataTypeFamily')  before instances ('TkTypeClassInstance',
-- 'TkTypeFamilyInstance', 'TkDataTypeFamilyInstance'); but also (as a side
-- effect of keeping transitivity property) it will put type classes and their
-- instances before other kinds.
--
-- Rewrite rules ('TkRule'), which are often named after a function, and then
-- pattern matches ('TkPatternMatch') are sorted after all other tags with the
-- same name.  Editors which keep the tags file order for matches of equal
-- priority, e.g. vim, will then list declarations first.
--
-- It satisfies the following properties:
--
-- * anti-symmetry
-- * reflexivity
-- * transitivity
-- * partial consistency with 'Eq' instance:
--
--   prop> a == b => compareTags a b == EQ
--
compareTags :: forall (tk :: TAG_KIND).
               Ord (TagAddress tk)
            => Tag tk -> Tag tk -> Ordering
compareTags t0 t1 = on compare tagName t0 t1
                    -- sort rules and then pattern matches after declarations
                 <> on compare precedence t0 t1
                    -- sort type classes / type families before their instances,
                    -- and take precedence over a file where they are defined.
                    --
                    -- This will also sort type classes and instances before any
                    -- other terms.
                 <> on compare getTkClass  t0 t1
                 <> on compare tagFilePath t0 t1
                 <> on compare tagAddr     t0 t1
                 <> on compare tagKind     t0 t1

    where
      precedence :: Tag tk -> Int
      precedence t = case tagKind t of
        TkRule         -> 1
        TkPatternMatch -> 2
        _              -> 0

      getTkClass :: Tag tk -> Maybe TagKind
      getTkClass t = case tagKind t of
        TkTypeClass              -> Just TkTypeClass
        TkTypeClassInstance      -> Just TkTypeClassInstance
        TkTypeFamily             -> Just TkTypeFamily
        TkTypeFamilyInstance     -> Just TkTypeFamilyInstance
        TkDataTypeFamily         -> Just TkDataTypeFamily
        TkDataTypeFamilyInstance -> Just TkDataTypeFamilyInstance
        _                        -> Nothing



-- | Combine tags from a single /GHC/ module with tags read from a tags file
-- with respect to the given ordering function, e.g. 'GhcTags.CTags.orderTags'
-- or 'GhcTags.ETags.orderTags'.
--
-- This is performance critical function.  Tags from the first list are
-- assumed to be from the same file. The module path and tag file paths must
-- be normalised and relative to the tags file directory.
-- Both lists must be sorted by the supplied comparison, which must compare
-- equal tags as 'EQ'.
--
-- Complexity: /O((n + m) log(k + 1))/, where /k/ is the largest group of tags
-- with equal comparison keys. Linear when comparison keys are unique.
--
combineTags :: (Tag tk -> Tag tk -> Ordering)
            -> RawFilePath
            -> [Tag tk] -> [Tag tk] -> [Tag tk]
combineTags compareFn modPath new old =
    concatMap dedup . groupBy (\a b -> compareFn a b == EQ) $ go new old
  where
    modPath' = rawFilePathToBS modPath
    -- Deduplicate only groups that contain at least one freshly generated tag.
    -- Old-only groups (tags from other modules passing through) must be kept
    -- intact: the etags format discards kind information, so two tags that were
    -- distinct when written (e.g. a type constructor and a data constructor
    -- from --no-filter) become identical after a round-trip and must not be
    -- silently collapsed on the next unrelated compilation.
    dedup group
      | any (\t -> modPath' == Text.encodeUtf8 (getRawFilePath (tagFilePath t))) group
      = nubOrd group
      | otherwise
      = group
    go as@(a : as') bs@(b : bs')
      | modPath' == Text.encodeUtf8 (getRawFilePath (tagFilePath b))
      = go as bs'
      | otherwise
      = case a `compareFn` b of
        LT -> a : go as' bs
        EQ -> a : go as' bs'
        GT -> b : go as  bs'
    go [] bs = filter (\b -> modPath' /= Text.encodeUtf8 (getRawFilePath (tagFilePath b))) bs
    go as [] = as
    {-# INLINE go #-}


-- | Keep a type signature in preference to term/function tags at the same
-- name, file and address. The input must be sorted by 'compareTags'. Other
-- locations and the signature's metadata are preserved.
filterSameLocationTags :: [Tag tk] -> [Tag tk]
filterSameLocationTags = concatMap preferSignature . groupBy sameLocation
  where
    sameLocation a b = on (==) tagName a b
                    && on (==) tagFilePath a b
                    && on (==) tagAddr a b

    preferSignature group
      | any ((== TkTypeSignature) . tagKind) group
      = filter (\tag -> tagKind tag /= TkTerm && tagKind tag /= TkFunction) group
      | otherwise
      = group


-- | Prepare freshly generated tags for one module. Remove redundant
-- declarations and arrange the survivors in the requested output order.
-- Prefer data constructors to same-named type constructors within each source
-- file. Signatures and definitions are reconciled in their AST binding groups
-- before reaching this step. Preserve the input order of surviving tags that
-- compare equal in the requested output order.
prepareTags :: (Tag tk -> Tag tk -> Ordering) -> [Tag tk] -> [Tag tk]
prepareTags compareFn tags = sortBy compareFn (filter (not . redundant) tags)
  where
    identifier tag = (tagName tag, tagFilePath tag)
    constructors = Set.fromList
      [ identifier tag
      | tag <- tags
      , tagKind tag `elem` [TkDataConstructor, TkGADTConstructor]
      ]

    redundant tag = case tagKind tag of
      TkTypeConstructor -> identifier tag `Set.member` constructors
      _                 -> False


-- | Append aliases prefixed by the defining module's name. Keep the original
-- tags and all declaration metadata. Module tags already name the module and
-- are not qualified again. Rewrite rules are not named by identifiers and
-- pattern matches do not declare names, so they are not qualified either.
-- Call this on freshly generated tags, before sorting; import aliases and
-- re-exports require information from the importing module.
addQualifiedTags :: Text -> [Tag tk] -> [Tag tk]
addQualifiedTags moduleName tags = tags ++
    [ tag {tagName = TagName (moduleName <> "." <> getTagName (tagName tag))}
    | tag <- tags
    , tagKind tag /= TkModule
    , tagKind tag /= TkRule
    , tagKind tag /= TkPatternMatch
    ]


-- | A left biased semigroup for 'Tag', which allows to merge 'TagFields' using
-- their monoid instance.
--
instance Semigroup (Tag tk) where
    a <> b = a { tagFields = tagFields a <> tagFields b }

--
--  GHC interface
--

-- | Create a 'Tag' from 'GhcTag'.
--
ghcTagToTag :: SingTagKind tk -> DynFlags
            -> GhcTag -> Maybe (Tag tk)
#if   MIN_VERSION_GHC(9,2)
ghcTagToTag sing _dynFlags GhcTag { gtSrcSpan, gtTag, gtKind, gtIsExported, gtFFI, gtHeader } =
#else
ghcTagToTag sing  dynFlags GhcTag { gtSrcSpan, gtTag, gtKind, gtIsExported, gtFFI, gtHeader } =
#endif
    case gtSrcSpan of
      UnhelpfulSpan {} -> Nothing
#if   MIN_VERSION_GHC(9,0)
      RealSrcSpan realSrcSpan _ ->
#else
      RealSrcSpan realSrcSpan ->
#endif
        Just $ Tag
          { tagName       = TagName (Text.decodeUtf8 gtTag)
          , tagFilePath   = TagFilePath
                          $ Text.decodeUtf8
                          $ bytesFS
                          $ srcSpanFile realSrcSpan

          , tagAddr       =
              case sing of
                SingETag -> TagLine    (srcSpanStartLine realSrcSpan)
                SingCTag -> TagLineCol (srcSpanStartLine realSrcSpan)
                                       (srcSpanStartCol realSrcSpan)

          , tagKind       = fromGhcTagKind gtKind
          , tagDefinition = NoTagDefinition

          , tagFields     = (    staticField
                              <> ffiField
                              <> headerField
                              <> kindField
                            ) sing
          }

  where
    fromGhcTagKind :: GhcTagKind -> TagKind
    fromGhcTagKind = \case
      GtkModule                     -> TkModule
      GtkTerm                       -> TkTerm
      GtkFunction                   -> TkFunction
      GtkTypeConstructor {}         -> TkTypeConstructor
      GtkDataConstructor {}         -> TkDataConstructor
      GtkGADTConstructor {}         -> TkGADTConstructor
      GtkRecordField                -> TkRecordField
      GtkTypeSynonym {}             -> TkTypeSynonym
      GtkTypeSignature {}           -> TkTypeSignature
      GtkTypeKindSignature {}       -> TkTypeSignature
      GtkPatternSynonym             -> TkPatternSynonym
      GtkTypeClass                  -> TkTypeClass
      GtkTypeClassMember {}         -> TkTypeClassMember
      GtkTypeClassInstance {}       -> TkTypeClassInstance
      GtkTypeClassInstanceMember {} -> TkTypeClassInstanceMember
      GtkTypeFamily {}              -> TkTypeFamily
      GtkTypeFamilyInstance {}      -> TkTypeFamilyInstance
      GtkDataTypeFamily {}          -> TkDataTypeFamily
      GtkDataTypeFamilyInstance {}  -> TkDataTypeFamilyInstance
      GtkForeignImport              -> TkForeignImport
      GtkForeignExport              -> TkForeignExport
      GtkRule                       -> TkRule
      GtkPatternMatch               -> TkPatternMatch

    -- static field (whether term is exported or not)
    staticField :: SingTagKind tk -> TagFields tk
    staticField = \case
      SingETag -> NoTagFields
      SingCTag ->
        TagFields $
          if gtIsExported
            then mempty
            else [fileField]

    -- ffi field
    ffiField :: SingTagKind tk -> TagFields tk
    ffiField = \case
      SingETag -> NoTagFields
      SingCTag ->
        TagFields $
          case gtFFI of
            Nothing  -> mempty
            Just ffi -> [TagField "ffi" (Text.pack ffi)]

    -- header field of foreign imports
    headerField :: SingTagKind tk -> TagFields tk
    headerField = \case
      SingETag -> NoTagFields
      SingCTag ->
        TagFields $
          case gtHeader of
            Nothing     -> mempty
            Just header -> [TagField "header" (Text.pack header)]


    -- 'TagFields' from 'GhcTagKind'
    kindField :: SingTagKind tk -> TagFields tk
    kindField = \case
      SingETag -> NoTagFields
      SingCTag ->
        case gtKind of
          GtkTypeClassInstance hsType ->
            mkField "instance" hsType

          GtkTypeClassInstanceMember hsType ->
            mkField "instance" hsType

          GtkTypeFamily (Just (hsTyVars, hsKind)) ->
            familyKindField hsTyVars hsKind

          GtkTypeFamilyInstance decl ->
            TagFields
              [ TagField
                  { fieldName = typeFieldName
                  , fieldValue = render decl
                  }
              ]

          GtkDataTypeFamily (Just (hsTyVars, hsKind)) ->
            familyKindField hsTyVars hsKind

          GtkDataTypeFamilyInstance (Just hsKind) ->
            mkField kindFieldName hsKind

          GtkTypeSignature hsSigWcType ->
            mkField typeFieldName hsSigWcType

          GtkTypeKindSignature hsSigType ->
            mkField kindFieldName hsSigType

          GtkTypeSynonym hsType ->
            mkField typeFieldName hsType

          GtkTypeConstructor (Just hsKind) ->
            mkField kindFieldName hsKind

          GtkDataConstructor decl ->
            TagFields
              [TagField
                { fieldName  = termFieldName
                , fieldValue = render decl
                }]

          GtkGADTConstructor decl ->
            TagFields
              [TagField
                { fieldName  = termFieldName
                , fieldValue = render decl
                }]

          GtkTypeClassMember hsType ->
            mkField typeFieldName hsType

          _ -> mempty


    kindFieldName, typeFieldName, termFieldName :: Text
    kindFieldName = "Kind" -- "kind" is reserved
    typeFieldName = "type"
    termFieldName = "term"

    --
    -- fields
    --

    mkField :: Out.Outputable p => Text -> p -> TagFields CTAG
    mkField fieldName  p =
      TagFields
        [ TagField
            { fieldName
            , fieldValue = render p
            }]

    -- kind of a type or data family: its arguments and result; consecutive
    -- invisible binders share a @forall@
    familyKindField :: (Out.Outputable kind, Out.Outputable bndr)
                    => [FamilyBinder] -> Either kind bndr -> TagFields CTAG
    familyKindField binders result =
        TagFields
          [ TagField
              { fieldName  = kindFieldName
              , fieldValue = go binders
              }]
      where
        go, goForall :: [FamilyBinder] -> Text

        go [] = either render render result
        go (VisibleBinder bndr : bndrs) =
          render bndr <> " -> " <> go bndrs
        go (InvisibleBinder bndr : bndrs) =
          "forall " <> render bndr <> goForall bndrs

        goForall (InvisibleBinder bndr : bndrs) =
          " " <> render bndr <> goForall bndrs
        goForall bndrs =
          ". " <> go bndrs

    render :: Out.Outputable p => p -> Text
    render hsType =
        Text.intercalate " " -- remove all line breaks, tabs and multiple spaces
      . Text.words
      . Text.pack
      . Out.renderWithContext
          Out.defaultSDocContext
            { Out.sdocStyle = Out.mkErrStyle Out.neverQualify
              -- names of declarations spliced by Template Haskell have uniques,
              -- e.g. @T_a3Or@, which change when the module is edited
            , Out.sdocSuppressUniques = True
            }
      . Out.ppr
      $ hsType
