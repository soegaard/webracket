# Goal 1 Provider Plan

Goal 1 is module-based WebRacket programs in the browser, without relying on
`eval` and without the old textual stdlib path. The provider strategy is
curated: use installed Racket providers when they compose cleanly, and use
WebRacket-owned staged providers when installed providers drag in contracts,
chaperones, expander internals, unsupported keyword metadata, or browser-hostile
runtime services.

## Provider Classes

- `installed-provider-graph`: an installed Racket library is extracted and
  composed through the module bridge. These rows need more than a one-function
  smoke before we trust them as broadly supported.
- `installed-provider-coverage`: a broader dashboard row for an installed
  provider that exercises several common APIs. These rows are intentionally
  separate from the basic smoke rows so failures can be classified without
  hiding the small signal.
- `installed-provider-diagnostic`: an expected-fail row for an API edge we want
  to keep visible without making the required dashboard red.
- `language-staged-provider`: a WebRacket-owned provider substitutes for a
  Racket library or a library-like surface. These providers are browser-first
  and deliberately avoid postponed features such as contracts, generic
  interfaces, chaperones, and impersonators unless explicitly documented.
- `staged-provider-slice`: staged original Racket code that is extracted or
  demodularized as a reusable provider, such as `io/format` and `regexp`.
- `ffi-module`: a module whose require implies an unsafe FFI bundle, such as
  `js/math` or `js/console`.

## Current Staged Providers

- `webracket/set`: hash-backed set operations. Contracts, generics,
  chaperones, and impersonators are postponed.
- `webracket/promise`: ordinary promise caching for browser programs. Advanced
  synchronization-oriented promise variants are postponed.
- `webracket/stream`: finite stream constructors and selectors for common
  module programs. It avoids importing the full `racket/stream` implementation;
  `stream` and `stream-cons` preserve the lazy syntax shape for staged streams,
  and staged streams expose `prop:sequence` so ordinary `for` clauses can
  iterate over them. The staged surface now includes finite helpers such as
  `stream-length`, `stream-ref`, `stream-tail`, `stream-take`, `stream-append`,
  `stream-map`, and `stream-filter`.
- `webracket/contract`: erased contracts. It preserves provider shape and common
  forms, but it does not enforce contracts.
- `webracket/file`: a small VFS-oriented file provider. This is useful for
  browser tests and examples, including `file-exists?`, `display-to-file`, and
  `file->string`, but it is not a complete host filesystem story.
- `webracket/private/format`: expansion-time route for `racket/format` that
  exposes the staged adapter while avoiding host expansion against the full
  contract-heavy installed provider.
- Retired staged compatibility shims include `webracket/list` and
  `webracket/dict`. They remain useful for focused regression tests, but
  explicit Goal 1 module requires now use the installed `racket/list` and
  `racket/dict` providers by default.

## Routing Rule

If `webracket/full` exposes a name that has a staged WebRacket provider, prefer
the staged provider over the installed provider. This keeps `webracket/full`
from accidentally becoming a tunnel into arbitrary installed Racket internals.

The driver uses one substitution table for both source-level `require` forms
and provider-graph fetching. Diagnostics can disable the table with
`--no-provider-substitutions`; required Goal 1 rows should normally leave it
enabled.

The table is represented in `driver.rkt` as structured records, not just pairs.
Each substitution has a classification and replacement pressure:

- `temporary-shim`: useful for Goal 1 progress, but the long-term direction is
  to replace it with original Racket code or a much thinner adapter.
- `runtime-owned`: WebRacket should probably keep owning it because browser,
  VFS, FFI, port, representation, or runtime behavior genuinely differs.
- `diagnostic-shim`: intentionally non-complete and present only so unrelated
  module graphs can keep moving while the real feature is postponed.
- `high` pressure means we should prefer bridge/runtime fixes over adding more
  staged API surface.
- `medium` pressure means the shim is acceptable temporarily, but new functions
  should still require a concrete reason.
- `low` pressure means the substitute is probably WebRacket-specific enough
  that replacing it with installed Racket code is not the main goal.

Each substitution also has an audit disposition:

- `keep-webracket-owned`: keep the WebRacket provider as the intended Goal 1
  route because runtime representation, browser/VFS behavior, or host boundary
  semantics differ from full Racket.
- `retire-soon`: actively look for a path back to original Racket code or a
  staged original provider once the named blocker is removed.
- `postpone`: keep the substitute visible, but do not spend Goal 1 effort on
  replacing it yet because the missing feature is outside the current browser
  module-program target.

The former concrete regression to guard was `compose` and `compose1`, where
installed `racket/function` could pull in keyword-preserving wrappers. That
path now passes real-provider diagnostics with substitutions disabled, so
`webracket/full` imports `racket/function` directly.

This rule should stay narrow. Earlier Goal 1 work routed several installed
providers through staged `webracket/*` modules; the default bridge now uses the
real installed providers for `racket/class`, `racket/dict`, `racket/function`,
`racket/list`, `racket/pretty`, `racket/sequence`, `racket/string`,
`racket/private/for`, and
`racket/private/kw` after their representative diagnostics reached runtime.

## Provider Substitution Audit

The current `racket/*` -> `webracket/*` substitutions are:

| Requested provider | Routed provider | Classification | Disposition | Reason |
| --- | --- | --- | --- | --- |
| `racket/contract`, `racket/contract/base`, `racket/contract/combinator`, `racket/contract/region`, selected `racket/contract/private/*` | `webracket/contract` | temporary shim | postpone | Erased contracts let module programs run before chaperones, impersonators, blame, and full contract enforcement are ready. |
| `racket/file` | `webracket/file` | runtime-owned | keep WebRacket-owned | Browser/VFS file behavior is not host filesystem behavior; use a WebRacket provider around the VFS. |
| `racket/format` | `webracket/private/format` | staged-original | keep WebRacket-owned | Source expansion must avoid the installed contract-heavy provider while the runtime uses the staged `racket-src/racket/format-web` and `io/format` slices. |
| `racket/generator` | `webracket/generator` | diagnostic shim | postpone | Generators depend on continuation prompts/composable continuations, which are not Goal 1. |
| `racket/hash` | `webracket/hash` | temporary shim | keep WebRacket-owned | Hash helpers should stay aligned with WebRacket's HAMT/runtime hash implementation and equality/hash-table representation. |
| `racket/mpair` | `webracket/mpair` | runtime-owned | keep WebRacket-owned | Mutable pairs are runtime representation work, not a good installed-provider dependency. |
| `racket/port` | `webracket/port` | runtime-owned | keep WebRacket-owned | Port behavior is tied to WebRacket string ports, VFS, and browser IO. |
| `racket/promise` | `webracket/promise` | runtime-owned | keep WebRacket-owned | Ordinary promise semantics are small and browser-local; synchronization-oriented variants remain later work. |
| `racket/set` | `webracket/set` | temporary shim | keep WebRacket-owned | Set support follows WebRacket hash/HAMT behavior and postpones contracts/generics/chaperones. |
| `racket/stream` | `webracket/stream` | temporary shim | postpone | Staged streams preserve lazy syntax for common cases; importing full stream internals is not the next Goal 1 lever. |
| `racket/unsafe/undefined` | `webracket/unsafe/undefined` | runtime-owned | keep WebRacket-owned | Runtime undefined values need WebRacket representation support. |
| `syntax/contract` | `webracket/syntax/contract` | temporary shim | postpone | Supports contract erasure at expansion/provider time. |

The immediate staged-provider audit result for the requested providers is:

- Retire soon: none.
- Keep WebRacket-owned: `racket/hash`, `racket/set`, `racket/promise`.
- Postpone: `racket/stream`.

`racket/format` now routes through `webracket/private/format` during source
expansion. Provider discovery also registers the staged
`racket-src/racket/format-web` report under the public `racket/format` name for
transitive installed-provider imports.

`racket/function` has been retired from this table: the real provider now
passes the module-bridge diagnostic and coverage rows with provider
substitutions disabled, so `webracket/full` imports it directly.

`racket/sequence` has also moved out of readiness-diagnostic territory for the
small public helper surface. The dashboard row `real-racket-sequence-coverage`
uses the real installed provider with provider substitutions disabled; the
remaining sequence compatibility work is concentrated in
`webracket/private/for`, where stream, flvector/fxvector, weak-hash, and
ephemeron-hash exports are explicitly postponed.

## Module-Bridge Public-Cell Elision Policy

The module bridge now uses a narrow, diagnostics-driven public-cell elision
policy instead of treating all installed providers alike.

Eligible classes under `--module-bridge-elide-public-cells` are:

- local user modules
- support-provider modules staged under bridge control
- WebRacket-owned installed providers such as `webracket/unsafe/dom`
- selected upstream Racket installed providers with proven-safe metadata

Current selected Racket installed providers are:

- `racket/private/list`
- `racket/list`
- `racket/private/more-scheme`
- `racket/private/string`
- `racket/string`

Those allowlisted Racket providers still must pass the existing safety checks:

- `plain-value-candidate?`
- immutable / non-mutated / non-undefined-sensitive export metadata
- phase-0 value-space only
- not dynamic-require-sensitive
- not reflection-visible
- not forced cell-backed by importer ABI

Third-party and unknown installed providers remain cell-backed. This keeps the
bridge policy reviewable while still removing the large internal scaffolding
cost from the known safe installed-provider surface.

Representative bridge results after the current policy:

- `hello-world`: installed-provider holdouts dropped from `94` to `2`
- `single-counter`: installed-provider holdouts dropped from `19` to `2`
- `todo-lists`: installed-provider holdouts dropped from `18` to `2`

The remaining installed-provider holdouts in those examples are syntax-literal
helper modules, not the audited `racket/...` provider set.

## Real Provider Readiness

Use `webify/goal1-dashboard.rkt --real-provider-readiness --jobs 4
--timeout 120 --memory-mb 1024` to run the slow no-substitution rows that keep
replacement pressure visible. These rows intentionally disable provider
substitutions and are not part of required coverage until they are fast and
stable enough under the bounded dashboard.

| Provider/frontier | Readiness row | Current blocker/action |
| --- | --- | --- |
| `webracket/contract` | `real-racket-contract-diagnostic` | Current failure is provider-graph extraction for real `racket/contract`; keep using erased-contract shims while narrowing the transitive provider graph and runtime primitive demand. |
| real installed providers | `real-racket-class-diagnostic`, `real-racket-dict-diagnostic`, `real-racket-dict-coverage-diagnostic`, `real-racket-function-diagnostic`, `real-racket-function-coverage-diagnostic`, `real-racket-list-diagnostic`, `real-racket-pretty-diagnostic`, `real-racket-pretty-coverage-diagnostic`, `real-racket-private-for-diagnostic`, `real-racket-private-kw-diagnostic` | These rows keep no-substitution real-provider pressure visible, but a 4-lane bounded run can still time out before row output. Promote one only after it passes the 120-second bounded dashboard reliably. |
| `racket/sequence` | `real-racket-sequence-coverage` | Promoted from readiness to required coverage for representative `sequence->list` use through the real installed provider. |

## `racket/list` Export Audit

The current installed-vs-staged audit shows 62 installed phase-0 exports and the
staged provider now covers all of those exports. The
host-side audit in `webify/test-webracket-list.rkt` pins that boundary so new
installed exports or accidental staged-provider regressions are visible. The
remaining compatibility notes are:

- Randomness-sensitive: `shuffle` is source-defined with the same Fisher-Yates
  shape as `racket/list` and WebRacket's current `random` primitive. Tests check
  permutation properties instead of expecting a host-Racket random sequence,
  because WebRacket's generator is intentionally lightweight and not yet
  Racket's documented MRG32k3a algorithm.
- Keyword-sensitive coverage: `add-between`, `remove-duplicates`, and
  `check-duplicates` are source-defined in `webracket/list`; keep them that way,
  because equivalent primitive forms do not generally preserve Racket's keyword
  surface.
- Error-shape coverage: the staged provider now rejects common bad shapes for
  prefix helpers, list update helpers, `argmin`/`argmax`, and splicing
  `add-between` cases instead of silently accepting them. The messages are not
  byte-for-byte contract messages, but the observable failure boundary is much
  closer to `racket/list`.
- Exact sequence fidelity: `in-combinations` and `in-permutations` currently
  return list-valued sequences. This is sufficient for Goal 1 module programs
  that use them in ordinary `for` clauses, but it is not the same
  generator-backed object shape as installed `racket/list`.
- Provider-ownership note: do not re-export equivalent primitives directly from
  `webracket/list` yet. Primitive aliases create extra reflection candidates
  such as both `webracket/list` and `racket/list` owning `append-map`.

## Current Full-Language Notes

- `webracket/full` is intentionally curated. Its surface manifest has an audit
  row for every add-on library, and each row must be either
  `real-provider-proven` or `webracket-owned` with a dashboard case. This keeps
  the full language from quietly growing into an unreviewed re-export of
  installed Racket.
- `racket/class` is now part of the curated `webracket/full` surface, backed by
  real-provider coverage. The extended dashboard
  rows `installed-racket-class-basic-coverage` and
  `installed-racket-class-advanced-coverage` exercise ordinary class creation,
  `init-field`, inheritance, `new`, `send`, `object?`, `is-a?`, interfaces,
  `class*`, `super`, `define/override`, keyword-style init arguments, and
  caught final-method override errors through the module bridge with provider
  substitutions disabled. The `full-class` row separately checks that
  `#lang webracket/full` exposes the class surface without an explicit
  `(require racket/class)`. That row must use the default staged `io/format`
  provider, because the class stack can demand `format` internally.
- Real-provider class diagnostics are intentionally separate from the older
  runtime-smoke class rows. Rows named `real-racket-class-*` run with
  `--no-provider-substitutions`, so `(require racket/class)` stays the installed
  Racket provider. Rows named `class-*` in `probe-installed-runtime-smoke.rkt`
  still use the transitional source-substitution smoke path and are useful for
  broad behavior coverage, but they should not be cited as proof that the public
  provider is unmodified.
- Current class audit:
  - `racket/class`: real installed provider in the `real-racket-class-*`
    dashboard diagnostics.
  - `racket/private/class-internal` and `racket/private/class-struct`: installed
    private providers with targeted seeding/repair for generated
    `unsafe-undefined` references.
  - `racket/private/kw`: staged support remains important for keyword method
    structures and `send/keyword-apply` compatibility in substituted smoke rows.
  - `webracket/contract`: erased contract provider used for class transitive
    contract dependencies; full contract/chaperone behavior remains outside the
    class claim.
  - `webracket/class`: transitional compatibility module used by legacy
    substitution paths, not the long-term proof vehicle for Goal 1.
- Class coverage now includes rich no-substitution diagnostics
  `real-racket-class-rich-diagnostic` and `real-racket-class-error-diagnostic`,
  plus broad substituted smokes for `inherit-field`, renamed methods,
  `rename-super`, `inherit/super`, `pubment`/`augment`, `overment`, `augride`,
  `inherit/inner`, `send/apply`, and `send/keyword-apply`.
- `webracket/full` exports the staged set surface, but set behavior is tracked
  through dedicated `webracket/set` dashboard rows. External explicit requires
  still need the module bridge path.
- Module programs obtain `format` through their formatting provider.
  `--no-io-format-provider` disables top-level provider composition for scripts;
  single-file programs on that path retain the bootstrap `format` and `fprintf`
  primitives. Provider-selection tests must distinguish the provider from those
  primitives instead of checking only that a simple formatting call succeeds.
- `racket/string` now uses the installed provider by default. The earlier
  staged route remains useful as a narrow regression shim, but it is no longer
  the Goal 1 default path for explicit module requires. The
  `real-racket-string-coverage` row is required coverage, not merely a
  readiness diagnostic.
- Coverage rows now exercise representative clusters for `racket/math`,
  `racket/path`, `racket/match`, `racket/sequence`, and the staged
  `webracket/file` VFS surface, not just single-function smoke tests.
- Additional coverage rows exercise staged `webracket/set`, `webracket/promise`,
  `webracket/stream`, real `racket/pretty`, `racket/hash`, and
  `racket/format`.
- Coverage rows also exercise `racket/bool`, `racket/bytes`, `racket/shared`,
  inferred `js/math` and `js/console` FFI bundles, and the staged regexp
  provider.
- Extended coverage rows exercise the runtime-adjacent providers that are
  intentionally narrow today: `racket/file` through the VFS substitute,
  `data/queue` through its contract-erased queue operations, and
  `racket/logging` through its currently exported contract surface.
- Sequence coverage is split into smaller dashboard rows so failures identify
  the prerequisite cluster: core list/vector/string/bytes/indexed generation,
  hash iteration plus `sequence-generate`, mutable lists, input-port byte/char
  and line sequences, `prop:sequence`, real-library pressure rows, and derived
  combinators such as `in-sequences`, `in-cycle`, `in-parallel`,
  `in-values-sequence`, `stop-before`, and `stop-after`. This is still not full
  `racket/private/for`, but explicit public helpers for `in-list`, `in-vector`,
  `in-string`, `in-range`, `in-inclusive-range`, and `in-naturals` are now
  covered. Optimized hash helper defaults and checker variants for ordinary,
  immutable, and mutable hashes are covered too. The staged provider also
  exports the upstream-style sequence entry points for integer, list,
  mutable-list, vector, string, bytes, input-port, and hash sequences, plus the
  internal `prop:gen-sequence`/`do-sequence` surface needed by installed
  provider code. `in-directory` is implemented through WebRacket's virtual
  filesystem-backed `directory-list`, `directory-exists?`, and path primitives.
  `sequence-add-between` is lazy, so it works with infinite producers such as
  `in-cycle` when a surrounding `for` clause bounds consumption.
  `in-files`/`in-glob`, flvector/fxvector sequences, weak/ephemeron hash
  sequence variants, original stream internals, custom sequence syntax, and
  some advanced sequence combinators remain later work.
- `racket/generator` is not part of Goal 1. It still routes to
  `webracket/generator`, a no-op shim, when encountered, because the original
  provider depends on continuation prompts and composable continuations. The
  dashboard keeps a diagnostic row for the eventual continuation/prompt
  milestone, but required Goal 1 sequence rows avoid generator-dependent
  behavior.
- `webify/for-provider-surface.rkt` compares original `racket/private/for`
  exports with the staged provider and classifies them as supported, postponed,
  or missing. Use it when deciding whether the next sequence feature belongs in
  the staged provider or should remain documented as postponed.
  The current audit has no unexpected `missing` exports. Postponed exports are
  grouped around flvector/fxvector generators, weak/ephemeron hash sequences,
  original stream/range internals, and file/glob traversal helpers; none are a
  current Goal 1 requirement without a concrete module-program demand.
- `racket/dict` now uses the installed provider by default. Coverage checks ordinary
  functions (`dict-map`, `dict-count`), sequence exports such as
  `in-dict-pairs`, capability predicates, mutation/update helpers, removal,
  clear/copy, `dict-map/copy`, and `keyword-apply/dict`.
- `racket/pretty` now uses the installed provider by default. Coverage is
  formatting-oriented: `pretty-format`, `pretty-print`,
  `pretty-write`, `pretty-display`, basic style-table helpers, and common
  pretty-print parameters, including the former `racket/treelist`
  `prop:stream` edge.
- `racket/file` routes to staged `webracket/file`. Treat it as a virtual
  filesystem provider, not a host filesystem provider. The current focus is
  portable functions such as `file-exists?`, `directory-list`,
  `display-to-file`, `file->string`, `file->value`, `file->list`,
  `write-to-file`, and `call-with-atomic-output-file`. Permission and file-type
  bit constants are exported for compatibility. `file->value` and `file->list`
  are reader-backed convenience wrappers; they are part of the staged API, but
  required Goal 1 runtime rows avoid depending on the incomplete reader runtime.
  Locks, preferences,
  path-closure discovery, links, timestamps, path normalization quirks, and
  host-specific filesystem effects are not Goal 1 requirements.

## Compatibility Policy

- Passing a basic dashboard row means the provider composes and one common use
  works.
- Passing a coverage row means a small representative API cluster works.
- Neither is a claim of full Racket compatibility.
- Passing or failing a diagnostic row does not affect required Goal 1 status; it
  records a known unsupported or fragile edge for later work.
- When a coverage row fails, decide whether to improve WebRacket primitives,
  improve a staged provider, or explicitly postpone that part of the API.
- For `high` pressure temporary shims, do not add new staged exports until
  checking whether a bridge/runtime fix would let the original provider compose.
  If a staged export is still added, document the reason and add a diagnostic
  or readiness row that keeps the replacement path visible.

## Dashboard Presets

- `--fast-required` is the tiny inner-loop preset. Use it before and after
  focused edits.
- `--coverage-core --warm-cache` is the everyday commit-time coverage preset
  for the curated Goal 1 surface. Use warmed-cache timings as the meaningful
  baseline. Prefer `--jobs 2` for the currently verified developer loop; use
  `--jobs 4` selectively while measuring row-level performance. Avoid judging
  cold `--no-cache-warmup` runs as semantic failures, since provider extraction
  can consume the whole row budget before row output.
- `--coverage-extended` is the broader provider/FFI confidence preset. Use it
  before larger Goal 1 checkpoints.
- `--tier coverage` still runs every coverage row, including both core and
  extended rows.
- `--real-provider-readiness` runs diagnostic rows with provider substitutions
  disabled. These rows may pass as staged providers are retired; their job is to
  show what is blocking or guarding replacement of staged providers with
  original Racket providers. Promote a row to required coverage only after it
  passes the bounded dashboard reliably with the shared provider cache warmed.
