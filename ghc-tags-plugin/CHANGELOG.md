# Revision history for ghctags

## 1.3.0.0 -- 2026-12-26

- Keep paths which are not valid UTF-8 when updating a tags file, except on
  Windows. They were converted from Latin-1 to UTF-8, so these tags pointed to
  files which don't exist, and `--prune` removed them.
- Make `--stream` more than ten times faster for large tags files: most lines are
  copied without parsing them. It was slower than updating them without it, now
  it's much faster and still needs much less memory.
- Drop support for GHC older than 9.6.
- Fix GHC panics caused by paths which are not plain ASCII: with GHC running in
  the C locale, with a tags file outside of the current directory, or if a path
  is not valid UTF-8.

## 1.2.1.0 -- 2026-12-25

- Tag the fields of record pattern synonyms as record fields, e.g. `x` and `y`
  of `pattern P {x, y} = (x, y)`.
- Recognise more exported names: pattern synonyms and their fields which are
  bundled with a type, e.g. `module M (T (.., P, x))`, and names qualified by the
  name of the module, e.g. `module M (M.lookup)`. Their tags had a `file:`
  field, and `--exported-only` skipped them.
- Don't tag default signatures, e.g. `default m :: Show a => a -> String`. They
  were tagged as a second declaration of the class member.

## 1.2.0.0 -- 2026-12-24

- Restore the `Kind` field of type and data families, which was missing with GHC
  9.8 or newer, and fix its format for data families. Invisible binders
  are quantified, e.g. `forall k. (a :: k) -> Type`.
- Remove a stray `Just` from the `type` field of type family instances, e.g.
  `type:Just type instance F Int = Bool`.
- Add the missing `Kind` field to standalone kind signatures, e.g.
  `Kind:Type -> Type` for `type T :: Type -> Type`.
- Omit GHC's internal suffixes from the fields of declarations spliced by
  Template Haskell, e.g. `type:T a` rather than `type:T_a3Or a_a3On`. The
  suffixes changed when unrelated parts of the module were edited.
- Keep tags without the `;"` separator after the address, as written by the
  `ctags` command of macOS or by `ctags --format=1`, and tags of sources which
  are not encoded in UTF-8. They were skipped as malformed, and lost when the
  plugin updated the tags file.
- Don't report headers of other tools as malformed lines.
- Sort the tags of an existing ctags file before adding new ones. Other tools can
  write them in a different order, e.g. `ctags --sort=foldcase`; `vim` did not
  find some of these tags after the plugin updated the file.
- Tag class instances whose heads contain kind applications or parentheses, e.g.
  `instance C @Type Int` or `instance (C Int)`.
- Add `-D` or `--derived-instances` to tag derived instances, from both
  `deriving` clauses and standalone deriving declarations, like class instances
  written by hand.
- Add `-P` or `--prune` to remove tags of source files which no longer exist,
  once at the start of each `ghc` run.

## 1.1.0.0 -- 2026-12-20

- Keep lock and temporary files in a `.ghc-tags-plugin` directory next to the
  tags file. It contains a `.gitignore` file, so `git` ignores it without any
  configuration. Symlinks to the same tags file share a lock, and `gtp-check`
  uses the same lock as the plugin. Lock files of previous versions, e.g.
  `.tags.lock` next to the `tags` file, are no longer used and can be deleted.
- Tag rewrite rules from `RULES` pragmas by their names, using the new kind `R`.
  They are sorted after declarations with the same name, are kept by
  `--exported-only` and `--no-locals`, and are not qualified by `--qualified`.
- Add the header file of foreign imports to ctags as the `header` field, restore
  the `ffi` field, which was missing with GHC 9.6 or newer, and tag imports of
  addresses, e.g. `"stdlib.h &free"`, `"dynamic"` and `"wrapper"` imports.
- Declarations of modules which export themselves, e.g. `module M (module M)`,
  are no longer marked as file-local, nor dropped by `--exported-only`.
- Add `-p` or `--pattern-matches` to tag constructors and pattern synonyms
  matched by patterns, using the new kind `P`. Pattern-match tags are sorted
  after declarations with the same name, are kept by `--exported-only` and
  `--no-locals`, and are not qualified by `--qualified`.
- Add `-x` or `--exported-only` to keep tags for exported declarations and `-L`
  or `--no-locals` to omit nested bindings while retaining top-level private
  declarations.
- Tag variables introduced by pattern bindings, including tuple, constructor,
  list, as-pattern, and record patterns. Preserve signature filtering and local
  scope, and include `where` declarations attached to pattern bindings.

## 1.0.0.0 -- 2026-10-28

**Breaking changes** (existing tags files must be regenerated):

- Kind characters for type and data families are swapped to follow the
  convention that uppercase denotes an instance: `f` = type family,
  `F` = type family instance, `d` = data family, `D` = data family instance.

- The type-signature kind character changed from `~` to `⊢`.

- Pattern synonym signatures now use the signature kind (`⊢`) instead of
  the pattern kind (`p`); unsigned pattern synonyms are unaffected.

- Relative tags file paths are now resolved from the nearest
  `cabal.project`, `cabal.project.local`, or `stack.yaml` rather than
  from the package's `*.cabal` directory.

- Extend `--debug` with wall-clock timings for lock acquisition, reading,
  parsing, generation, merging, writing, and the complete update. Cover ctags,
  streaming ctags, etags, and Template Haskell updates without double-counting
  nested streaming stages.

- Add `--no-filter` / `-F` to retain signature/definition pairs and same-named
  type/data constructors. Filtering remains enabled by default.

- Correct export flags for associated type/data family instances and type defaults.
  Tag defaults using the family name rather than the right-hand-side type, and
  keep data-instance constructors private unless their exports include them.

- Omit `file:` on default and instance methods exported through their class,
  including instance signatures, while retaining it on nested local bindings.

- Emit pattern synonym signatures with the signature kind (`⊢`) and a `type:`
  field, suppressing the corresponding pattern definition tags. Unsigned pattern
  definitions retain the pattern kind (`p`).

- Add `--qualified` to emit defining-module-qualified names alongside ordinary
  names, including Template Haskell declarations, in ctags and etags output.

- Extend `gtp-check` with duplicate declaration reports, source file and line
  checks, and comparison of ctags and etags declaration locations, preserving
  duplicate counts and resolving paths relative to each tags file.


- Resolve relative tags paths from the nearest `cabal.project` or `stack.yaml`,
  honoring `STACK_YAML`. Warn and fall back to the package directory when no
  project configuration is found.

- Extend `gtp-check` with `--etags`/`-e`, parsed tag counts, ctags program/version
  metadata, parser diagnostics and warnings for unsorted ctags files.

- Refresh ctags metadata during Template Haskell updates, replacing stale or
  missing headers. Correct signature and type/data-family kind descriptions.

- Keep local bindings when an unrelated binding with the same name has a signature.

- Filter etags declarations before applying file/line ordering, consistently
  removing redundant definitions and type constructors in both output formats.

- Apply signature filtering to Template Haskell updates, removing redundant
  function tags even when generated declarations share the same source location.

- Preserve source filenames when Template Haskell updates an etags file
  containing tags from multiple modules.

- Recover valid tags before and after malformed records, report skipped input,
  and continue updating damaged tags files, including streaming and TH updates.

- Write tags atomically: output is staged to a private temporary file beside
  the destination and published with a rename. Concurrent readers always see a
  complete file; a failed or aborted update never corrupts the existing tags.
  The temporary file inherits the destination's permissions before publication.

- Remove duplicate tags consistently in streaming and non-streaming updates,
  including when the existing tags file is empty.

- Identify compiled modules relative to the tags directory, keeping modules with
  the same source path in different packages separate in shared tags files.

## 0.6.2.0 -- 2026-03-08

- `GHC-9.14` support.
- `GHC-9.12` support.

## 0.6.1.1 -- 2024-07-21

- `GHC-9.10` support.

## 0.6.0.0 -- 2023-05-01

- `GHC-9.6` support; dropped support of `GHC-8.8`.

## 0.5.1.0

- tags for local bindings (from `where` clauses)
- tags for modules

## 0.5.0.0

- tags of instance methods & signatures
- fixed a case in which generated ctags where missing headers

## 0.4.0.2

* Fixed a bug: no headers for ctag file when `--stream` option was not set.

## 0.4.0.1

* `ghc-tags-plugin` is now compatible with `GHC-9.4`.
  **NOTE**: `GHC-9.4` includes a [fix][ghc-issue-20417], which makes `cabal`
  cache mechanism work properly when plugins are enabled.

## 0.4.0.0 -- 2022-01-09

* `ghc-tags-plugin` is now compatible with `GHC-9.2`
* `--stream` option, only effective for `ctags`; When enabled,
  `ghc-tags-plugin` streams existing tags when adding the tags found in a new
  module.  Without this option the tags file is read at once into memory.

## 0.3.0.0 -- 2021-05-01

* filter adjacents tags: preserve only type signatures (filter out adjacent
  terms) or data constructors (filter out adjacent type constructors).
* fix emacs support: ghc-tags-plugin can now correctly display multiple tags
  (e.g. instance declarations).  Thanks to @nfrisby for finding out how to do
  that.

## 0.2.4.0 -- 2020-09-08

* `ghc-tags-vim` a vim plugin which helps to maintain a `cabal.project.local` file.
* better tag info

## 0.2.3.0 -- 2020-08-07

* Generate tags for template haskell splices (requires at least `GHC-8.10`).
* Include types of class methods.

## 0.2.0.0 -- 2020-04-12

* Fixed bug [#37][issue-37]
* Added `--debug` flag

## 0.1.6.0 -- 2020-03-24

* support etags files
* various bug fixes
* type level information (not type checked!), from the parsed tree, including:
  type of instances (instance context & instance head), types of `GADTs`
  constructors, rhs of type synonyms, kinds of type or data families.
* expanded ctags pseudo tags with descriptions of fields and tag kinds

## 0.1.5.0 -- 2020-03-13

* concurrency safety - protection `tags` file using a file lock

## 0.1.4.0 -- 2020-03-11

* Tags for default instances of associated (data) type familes.
* Added path argument, can be passed using `-fplugin-opt=Plugin.GhcTags:../tags`.
* Wrapped `IOExceptions`, so when it will happen it will be obvious that the
  plugin failed not `ghc`
* Fixed the tag ordering function to be fullfil the transitivness property.

## 0.1.3.0 -- 2020-03-08

* Change order of tags: type classes, type families and data type families are
  sorted before their instances.  If one is using multipe tags (the default),
  the order of them also matters (i.e. in the vim `tags` option).

## 0.1.2.0 -- 2020-03-05

* Preserve tag information in ctags generated files
* Support `file:` tags (exported / not exported terms)
* Added a test-suite (golden tests and property tests)

## 0.1.1.0 -- 2020-03-03

* Added support for tag's kinds.
* Added various file headers

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.

[ghc-issue-20417]: https://gitlab.haskell.org/ghc/ghc/-/issues/20417
[issue-37]: https://github.com/coot/ghc-tags-plugin/issues/37
