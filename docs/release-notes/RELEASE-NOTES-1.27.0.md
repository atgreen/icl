# ICL 1.27.0 Release Notes

## Summary

Feature release: two more Common Lisp implementations work as backends —
[Miser](https://github.com/coalton-lang/miser) and
[EGCL](https://github.com/atgreen/evergreen) (Evergreen Common Lisp) — and both
start from a cached image, as SBCL does.

## New Features

### Miser backend

- `icl --lisp miser` runs Miser as the inferior Lisp. Evaluation, completion,
  documentation, `,describe`, `,trace`, `,threads`, `,slots`,
  `,callers`/`,callees`, `,disassemble` and the browser interface all work.
- Miser is auto-detected when no other implementation is installed; it comes
  after the conventional implementations in the search order.
- Not available on Miser: the interactive debugger, the statistical profiler
  and flame graphs, and `,references`.

### EGCL backend

- `icl --lisp egcl` runs Evergreen Common Lisp as the inferior Lisp, tested
  with EGCL 0.5.1. EGCL is last in the auto-detect order.
- Not available on EGCL: the interactive debugger, the statistical profiler
  and flame graphs, and slot and class-relationship introspection. Its Slynk
  connection is single-threaded, so one evaluation runs at a time.

### Cached images for EGCL and Miser

- The image cache is now a per-implementation protocol rather than SBCL-only.
  EGCL dumps a `save-lisp-and-die` core (`egcl --image <image> -- <port>`) and
  Miser saves a world (`miser <image> <port>`); each is built the first time
  the backend is used and reused after that. A Miser backend comes up in about
  a second instead of four.
- The cache key carries the implementation's own version — for Miser, its ABI
  fingerprint as well — so upgrading the implementation builds a fresh image.
- `--no-cache` skips images for every implementation.

## Bug Fixes

- `,slots` works. It tested the printed form of the object in ICL's own image,
  so it answered "Not a standard-object" for everything; the object is now
  inspected in the backend, and an expression that signals is reported instead
  of hanging the session.
- `,callers`, `,callees` and `,references` find symbols in the REPL's current
  package. They sent an uninterned symbol, which names no function, so they
  never found anything.
- `,references` on a backend without that query says so instead of failing
  with a type error.
- `,source` on a file that is not on the local filesystem no longer drops the
  connection: the form that reads the file remotely named symbols in ICL's own
  package, which the backend could not read.
- `-b` and the commands that open a browser tab report a failure to launch the
  browser (for example when `xdg-open` is missing), with the URL to open by
  hand, instead of doing nothing.
- The image cache reads the version from `--version` output wherever it
  appears on the line, rather than assuming it is the second word.

## Breaking Changes

None.

## Dependencies

- Slynk now comes from the [atgreen/sly](https://github.com/atgreen/sly) fork
  (branch `egcl`), which adds the Miser and EGCL backends. It is based on SLY
  `b01993cf`, slightly older than the upstream snapshot 1.26.0 shipped.
