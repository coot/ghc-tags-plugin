# Revision history for ghc-tags-core

## 1.3.0.0 -- 2026-12-26

- Drop support for GHC older than 9.6.
- **Breaking**: `TagFilePath` is an `OsPath` rather than `Text`, and `combineTags`
  takes an `OsPath`. Remove `RawFilePath` and the functions for it: use
  `System.OsPath`, and `filePathFromBytes` and `filePathToBytes` from
  `GhcTags.Utils`.
- **Breaking**: rename `getRawFilePath` to `getTagFilePath`.
- Keep the bytes of paths which are not valid UTF-8 when parsing and formatting
  tags files, except on Windows. They were read as Latin-1, and written back in
  UTF-8.
- Add `filePathFromFastString`.
- Add `canonicalLine`, which recognises lines of a ctags file which can be copied
  without parsing them.
- Fix `ghcTagToTag` for paths which are not plain ASCII. It threw an exception if
  GHC ran in the C locale, or if a path was not valid UTF-8.

## 1.2.1.0 -- 2026-12-25

- Tag the fields of record pattern synonyms as record fields, e.g. `x` and `y`
  of `pattern P {x, y} = (x, y)`.
- Recognise more exported names: pattern synonyms and their fields which are
  bundled with a type, e.g. `module M (T (.., P, x))`, and names qualified by the
  name of the module, e.g. `module M (M.lookup)`. Their tags had a `file:`
  field.
- Don't tag default signatures, e.g. `default m :: Show a => a -> String`. They
  were tagged as a second declaration of the class member.

## 1.2.0.0 -- 2026-12-24

- Fix the `Kind` field of type and data families, which was missing with GHC 9.8
  or newer, and malformed for data families, e.g. `([a], Left Type)`.
  Invisible binders are quantified, e.g. `forall k. (a :: k) -> Type`.
- Remove a stray `Just` from the `type` field of type family instances, e.g.
  `type:Just type instance F Int = Bool`.
- Add the missing `Kind` field to standalone kind signatures, e.g.
  `Kind:Type -> Type` for `type T :: Type -> Type`.
- Omit GHC's internal suffixes from the fields of declarations spliced by
  Template Haskell, e.g. `type:T a` rather than `type:T_a3Or a_a3On`. The
  suffixes changed when unrelated parts of the module were edited.
- Parse ctags without the `;"` separator after the address, as written by the
  `ctags` command of macOS or by `ctags --format=1`. Search patterns can contain
  `;"` too, e.g. `/^#define SEPARATOR ";"$/`.
- Parse the headers of other tools. Unknown ones, e.g. `!_TAG_PROC_CWD` of
  Universal Ctags, are parsed as a `PseudoTag`. The comment can be missing, as in
  headers of `hasktags`.
- Read names, search patterns etc. which are not valid UTF-8 as Latin-1, e.g.
  tags of Latin-1 sources. They caused an exception with `parseTagsFile`, and
  `parseTagsFileRecovering` dropped these lines.
- `formatHeader` always writes `utf-8` as the `FileEncoding`, since this is how
  we encode tags files.
- **Breaking**: `GtkTypeFamily` and `GtkDataTypeFamily` carry `FamilyBinder`s,
  which distinguish visible and invisible binders.
- **Breaking**: `GtkTypeFamilyInstance` carries a `TyFamInstDecl` rather than a
  `Maybe`, which was always a `Just`.
- Tag class instances whose heads contain kind applications or parentheses, e.g.
  `instance C @Type Int` or `instance (C Int)`.
- **Breaking**: `getGhcTags` and `hsDeclsToGhcTags` require a `DerivedInstances`
  argument after `PatternMatches`. Pass `ExcludeDerivedInstances` for the
  previous behaviour, or `IncludeDerivedInstances` to also tag instances derived
  by `deriving` clauses and standalone deriving declarations.

## 1.1.0.0 -- 2026-12-20

- **Breaking**: add the `GtkRule` and `TkRule` kinds, and tag rewrite rules by
  their names. The ctags kind `R` is parsed as `TkRule` rather than
  `CharKind 'R'`. Rules whose names are empty or contain control characters,
  e.g. tabs, are skipped. `compareTags` sorts rules after declarations with the
  same name; `addQualifiedTags` does not qualify them.
- **Breaking**: add the `GtkPatternMatch` and `TkPatternMatch` kinds. The ctags
  kind `P` is parsed as `TkPatternMatch` rather than `CharKind 'P'`.
- **Breaking**: `getGhcTags` and `hsDeclsToGhcTags` require a `PatternMatches`
  argument after the `Filter`. Pass `ExcludePatternMatches` for the previous
  behaviour, or `IncludePatternMatches` to also tag constructors and pattern
  synonyms matched by patterns, in the same pass over the syntax tree.
  Generate at most one tag per name and line, and skip built-in syntax and
  types.
- Mark instance members (methods, instance signatures, and associated type and
  data instances) and top-level type and data family instances as exported,
  whatever the export list says: instances are always exported. Constructors
  and record fields of data instances still follow the export list.
- **Breaking**: add the `gtHeader` field to `GhcTag`, and write it to ctags as the
  `header` field of foreign imports.
- **Breaking**: add the `gtIsLocal` field to `GhcTag`, which is `True` for bindings
  nested inside declarations.
- Fix the `ffi` field of foreign imports, which was missing with GHC 9.6 or
  newer; it is now the name of the foreign object rather than the quoted entity
  string. Tag imports of addresses, e.g. `"stdlib.h &free"`, `"dynamic"` and
  `"wrapper"` imports.
- Mark all top-level declarations as exported in modules which export
  themselves, e.g. `module M (module M)`.
- `compareTags` sorts pattern matches after other tags with the same name;
  `addQualifiedTags` does not qualify them.
- Extract term tags from pattern bindings, preserving each variable's location,
  export status, and signature filtering. Handle record puns and traverse the
  pattern binding's `where` declarations.

## 1.0.0.0 -- 2026-10-28

- **Breaking**: `getGhcTags` and `hsDeclsToGhcTags` now require a leading
  `Filter` argument. Pass `RemoveTerms` for the previous behaviour (suppress
  term/function tags that have a type signature in the same binding group) or
  `RetainAll` to keep both.

- Respect class exports for associated family instances and defaults, and direct
  exports of associated families. Name default equations after their family,
  retaining their left-hand-side location, and check data constructors separately.

- Use class member exports for default methods and instance methods, including
  instance signatures. Keep nested local bindings private, even when their names
  match exported methods.

- Classify pattern synonym signatures as type signatures, retaining their type
  metadata. Suppress pattern definition tags when a signature exists in the same
  binding group, as for functions, and retain unsigned pattern definitions.

- Add `addQualifiedTags` to retain ordinary tags and add aliases prefixed by
  their defining module, preserving declaration metadata and module tags.

- Reconcile signatures and definitions within their AST binding groups, keeping
  unsigned bindings with the same name in other scopes and visiting nested bindings
  even when the enclosing definition is replaced by its signature.

- Filter redundant type constructors by name and source file, independently of
  adjacency, then stably sort the surviving tags in the requested output order.

- Filter redundant functions at a signature's source location, retaining its
  metadata and keeping declarations from different files separate.

- Deduplicate non-streaming tag updates within equal comparison groups using
  ordered sets, avoiding a quadratic scan across the entire tags file while
  preserving distinct metadata and tag order.

- Check the parent type or class when marking members as exported through a
  wildcard export, keeping unrelated constructors, fields and methods private.

- Add recovering ctags and etags parsers that return skipped-line diagnostics
  alongside valid records, including records after damaged lines or sections.
  Keep strict file parsers and prevent ctags names and paths spanning lines.

- Match complete module paths when replacing tags, preserving files with matching
  filename or directory suffixes.

## 0.6.2.0 -- 2026-03-08

- `GHC-9.14` support.
- `GHC-9.12` support.

## 0.6.1.1 -- 2024-07-21

- `GHC-9.10` support.

## 0.6.1.0 -- 2024-02-11

- `GHC-9.8` support; droppped support of `GHC-{8.10, 9.0, 9.2}`.

## 0.6.0.0 -- 2023-05-01

- `GHC-9.6` support; dropped support of `GHC-8.8`.

## 0.5.0.0

- Removed dependency on `pipes` package, some functionality moved to
  `ghc-tags-pipes` package.

## 0.4.2.2

- Added `Ord` instances: `TagDefinition`, `TagFields`, `Tag`

## 0.4.2.1

- Changed the `ghc` cabal flag in `ghc-tags-core` into `ghc-lib` flag.

## 0.4.2.0

* Added `ghc` cabal flag, when not set, `ghc-tags-core` will be build with
  `ghc-lib` instead of `ghc` library.  By default `ghc-tags-core` is built with
  `ghc` library.

## 0.4.0.0

* Record tags for instance methods.
* Added instance method tag field which records instance head
* Changed `Semigroup` instance for `TagFields` (a left biased monoid isomorphic
  with `Map` monoid instance, rather than the free monoid)
* Added `Semigroup` instance for `Tag` type (a left biased monoid)
* Changed `TagKind` type: not indexed by `TAG_KIND`
* Added `CTagMap` and `ETagMap` with parsers & formatters (for used by
  `ghc-tag`)

## 0.3.1.1 -- 2022-08-05

* Support `GHC-9.4`

## 0.2.4.0 -- 2020-09-08

* Type family and data type family kind contains all bound type variables (with
  their kind if they are given)
* Type family instances: include the resulting type
* Data type family instances: include the resulting kind
* Data constructor tags cary the contstructor declaration 

## 0.2.3.0 -- 2020-08-07

* Added `hsDeclsToGhcTags`.
* Type signatures for class method.

## 0.2.0.0 -- 2020-04-12

* Use `Text` to represent file names; Parsers are using `ByteString` as input
  rather than `Text`, which allows to normalise `FilePath` when parsing data
  using `filepath-bytestring` library.

## 0.1.0.0 -- 2020-03-24

* Normalise 'tagFilePath' for tags which are returned by the parsers.
* Added `GhcTag`, some of the constructor contains type level information which
  is used to form `CTagFields`.
* Added ctag [pseudo header](https://docs.ctags.io/en/latest/man/ctags-client-tools.7.html#pseudo-tags) parser

## 0.2.4.1 -- 2021-03-15

* Support `GHC-9.0`
* vim-plugin: better parser of ghc-pkg output
