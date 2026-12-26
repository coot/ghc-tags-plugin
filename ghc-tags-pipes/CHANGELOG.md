# Revision history for ghc-tags-pipes

## 0.3.0.0 -- 2026-12-26

- Drop support for GHC older than 9.6.
- **Breaking**: paths of modules are `OsPath`s, as in `ghc-tags-core-1.3`.
- **Breaking**: `runCombineTagsPipe` takes the new tags as an argument and returns
  the remaining ones, rather than keeping them in `StateT`.
- Make `combineTagsStream` faster.
- Add `combineCTagsStream`: it writes the same tags as `combineTagsStream`, but
  copies most lines of the old file without parsing them.

## 0.2.0.1 -- 2026-10-23

## 0.2.0.0 -- 2026-10-22

- Recover streamed tags after malformed lines. Add `tagParserWithWarnings` to
  report skipped records without stopping tag updates.

- Add a complete streaming merge that removes duplicates from old and new tags,
  retaining distinct tags with equal sorting keys.

- Match complete module paths when merging streamed tags, preserving files with
  matching filename or directory suffixes.

## 0.1.1.0 -- 2023-05-01

* `GHC-9.6` support.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
