# Revision history for scripths


## 0.5.7.0 -- 2026-12-30
* **Unified Markdown render mode (`--mode`)**: replaced the two-flag
  `--code-style` / `--output-style` options (and `CodeStyle`, `OutputStyle`,
  `RenderOptions`) with a single `--mode=notebook|raw|document` flag and
  `RenderMode` (`RenderNotebook`, `RenderRaw`, `RenderDocument`).
  `--mode=document` replaces executed code blocks with their raw unquoted
  output (ideal for generating manuals/reports); `--in-place` rejects
  `--mode=document`.
* **API discovery subcommands (`ScriptHs.Discovery`)**: added `scripths search`,
  `browse` (with repeatable `-m`/`--match` filters), `info`, and `type`,
  sharing the exact package resolution plan with script execution and
  supporting `--project`, `--limit`, and `--json`.
* **Static `:import` directives (`ScriptHs.Import`)**: import local files,
  Markdown `#Fragment` sections, or `sha256:`-pinned/cached remote URLs via
  `:import <path-or-url>[#Fragment] as <Mod> [sha256:<hex>]`, controlled by
  `--frozen`, `--refresh-imports`, and `--no-remote-imports`.
* **Structured diagnostics & `--json` output (`ScriptHs.Json`,
  `ScriptHs.Diagnostic`)**: zero-dependency JSON codec and versioned
  machine-readable run/discovery output, parsing GHC `-fdiagnostics-as-json`
  with error codes, locations, and compiler suggestions.
* **Execution engine overhaul (`ScriptHs.Run`)**: structured `executeScript` /
  `executeCells` API, bounded execution (`--timeout`, `--max-output` UTF-8 byte
  cap), live stdout streaming, direct `ghci` fast path when no Cabal packages
  are required, reusable workspace/package-db staleness detection, isolated
  per-run build directories for safe parallel execution, and `--offline` mode.
* **CLI ergonomics**: added `-e`/`--eval` (repeatable, with inline `import ...;`
  splitting), stdin (`-`) execution, `-d`/`--dep`, `--project` alias for
  `--package`, `--verbose`, `help <topic>`, and subcommand typo suggestions.
* **Strict portable notebook replay & atomic writes (`ScriptHs.Notebook`)**:
  `--strict` fails on any cell error and rejects non-portable features;
  `-o` / `--in-place` now write atomically.
* **Parser, renderer, and Markdown fixes**: leading `#!` shebang support with
  preserved line numbers, multi-line `import` continuations, multi-line type
  signatures, additional declaration keywords (`infix*`, `foreign`, `pattern`,
  `deriving`), `LANGUAGE`/`OPTIONS_GHC` pragma translation for GHCi, improved
  multi-line `let … in …` handling, and O(n) Markdown prose parsing.

## 0.5.6.0 -- 2026-12-28
* Type signatures naming several variables (`a, b :: Int`) or operators
  (`(<+>), plus :: Int -> Int -> Int`) are recognised as declarations, so they
  merge with their bindings instead of failing with "lacks an accompanying
  binding". Operator definitions (`(<+>) = (+)`) are declarations too.
* Multi-line top-level `let` blocks work: the `let` is dropped and the block is
  shifted left to its layout column, so the bindings become ordinary
  declarations (in GHCi and in compiled cells). A multi-line `let … in …`
  expression is left untouched.
* Scripts under a path with an all-digit directory (e.g. `/tmp/test-1000/`)
  no longer produce an invalid cabal package name.
* Add allow newer as a package directive

## 0.5.5.0 -- 2026-08-15
* An untagged code fence (bare ```` ``` ````) is no longer a code block: it
  stays prose, verbatim. Only fences with an explicit language tag parse as
  `CodeBlock`; there is no language to execute an untagged fence under.

## 0.5.4.2 -- 2026-08-13
* fixes heuristic to parse binds.
* declarations separated by a single blank line and/or comment lines merge into one `:{ … :}` block, so mutually recursive definitions with commented section headers load together. A double blank line still splits blocks.

## 0.5.3.1 -- 2026-06-28
* Merge consecutive blank lines.

## 0.5.3.0 -- 2026-06-23
* **Line-numbered errors**: every rendered block carries a `{-# LINE #-}`
  pragma with its original source line, so GHC diagnostics point at the real
  line in your script or notebook cell instead of a position inside the
  generated GHCi input.

## 0.5.2.0 -- 2026-06-16
* **Styling with `RenderOptions`.** You can now have the output quoted vs unquoted
  and the code shown or not (code not shown is if you want to export the results only).
  Thanks to @tchoutri
* **Blank-line fix**: whitespace-only prose between two code fences no longer
  becomes a spurious empty prose segment.

## 0.4.1.0 -- 2026-05-31
* **Custom-prelude support**: auto print (our hook to route everything but strings to show)
  now doesn't assume a prelude.
* **Cleaner error rendering** (notebooks): don't leak internals when printing errors.
* **UTF-8 output**: captured notebook output is decoded as UTF-8.
* **Friendlier errors**: a missing input file reports `No such file or directory`
  instead of a raw exception; a failing `.ghci` script's stderr is scrubbed too;
  cell-end markers carry a per-run nonce so cell output can't spoof a boundary.
* **Version tag**: files may carry a first-line tag recording the scripths that
  wrote them — `-- scripths: X` in `.ghci`/`.hs` scripts, `<!-- scripths: X -->`
  in `.md`/`.markdown` notebooks. Running a file that declares a *newer* scripths
  than the binary prints a warning and continues. scripths stamps/refreshes the
  tag when it writes a notebook (`-o`/`--in-place`); stdout output is left
  unstamped. The tag is recognised after a leading `#!` shebang (scripts) or YAML
  frontmatter block (notebooks), tolerating a BOM, CRLF, and indentation.
  Behaviour change: the first `--in-place` run on an existing notebook inserts the
  `<!-- scripths: X -->` line (and normalises leading blank lines), a one-time
  visible diff in tracked files; it is invisible when rendered and idempotent
  thereafter.
* **`scripths --version` / `-v`** prints the scripths version.

## 0.4.0.1 -- 2026-05-30
* Parse pandoc markdown code fences as Haskell code fences.

## 0.4.0.0 -- 2026-05-29

* **`OverloadedStrings` on by default** in every scripths repl, so string literals
  work directly as `Text` / `ByteString`.
* **Compile-time Template Haskell now sees your working directory**: notebooks
  using TH (e.g. `$(declareTable "./data/x.db" …)`) have their body bracketed with
  a compile-time `setCurrentDirectory`, so splices that read files at compile time
  resolve `./relative` paths against your tree instead of the throwaway project
  dir. Only added when the notebook actually uses TH.
* **In-place notebooks**: `-i` / `--in-place` rewrites a notebook over itself,
  stripping and replacing previously rendered output. `reassemble` is now
  idempotent — re-running no longer accumulates blank lines around code fences.
* **Inline block errors**: a code block that fails to compile now renders its GHC
  diagnostic beneath the block (stdout and stderr are captured as one ordered
  stream) instead of producing silent empty output.
* **Second local package**: new `-- cabal: packages: <dir>, …` directive for
  depending on non-enclosing local packages (relative to the script). Local
  package names — from `packages:`, `--package`, or the enclosing project — are
  now added to the synthetic `build-depends` automatically, so their modules
  import without a separate `build-depends` line.
* **Output marker renamed** from `sabela:mime` to `scripths:mime`. The legacy
  marker is still recognised when re-parsing older notebooks.

## 0.3.3.0 -- 2026-05-24

* Build against **local packages**: auto-include the enclosing cabal project when a
  `build-depends` names it (zero-config; `--no-local-project` to disable), and a
  repeatable `--package DIR` / `-p DIR` flag for sibling/sub-library checkouts. Lets
  documentation build against an unreleased local working tree.
* New `-- cabal: source-repository-package: <location> <ref> [subdir]` directive for
  pinning a pushed git commit/tag reproducibly; rendered into the generated
  `cabal.project`.
* `CabalMeta` gains `metaSourceRepos` and `metaUnknownKeys`; unrecognised `-- cabal:`
  keys now warn to stderr (instead of being silently dropped).
* The generated `cabal.project` is regenerated each run (guarded by a `-- managed by
  scripths` sentinel so hand-edited project files are preserved), replacing the old
  write-once behaviour. Rewrote the CLI argument parser.

## 0.3.1.0 -- 2026-04-23

* Better block parsing when there are function signatures and comments.

## 0.3.0.1 -- 2026-03-14

* improve block parsing

## 0.2.0.2 -- 2026-03-14

* Stop adding extra white space to code cells.

## 0.2.0.1 -- 2026-03-01

* Fix issue with SVG mime type.

## 0.2.0.0 -- 2026-03-01

* Add mime type to output.

* Make blocks out of single lines of code as well.

## 0.1.0.2 -- 2026-02-28

* Make blocks out of single lines of code as well.

## 0.1.0.1 -- 2026-02-24

* Fix code newline behaviour for code fencing.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
