# WebRacket Documentation Style and Principles

This file is the editorial guide for the WebRacket manual. Apply it when
writing, reviewing, or revising files in `pkgs/webracket-doc/scribblings/`.
Read it alongside the [documentation maintenance rules](pkgs/webracket-doc/scribblings/AGENTS.md),
which describe the local spelling and rendering checks.

The guide combines the [Racket reference-documentation style](https://docs.racket-lang.org/style/reference-style.html)
and [Scribble manual-writing documentation](https://docs.racket-lang.org/scribble/plt-manuals.html)
with WebRacket-specific conventions.
When a description and the implementation disagree, verify the implementation
and tests before correcting the documentation. Do not invent a guarantee or
silently change a behavioral claim.

## 1. Purpose and audience

- Write for **WebRacket users** developing and deploying Racket applications.
  Assume familiarity with Racket, but explain WebAssembly, browser, FFI, and
  separate-compilation concepts before relying on them.
- Use task-oriented introductions for installation, development, and deployment.
  In reference entries, specify observable behavior precisely.
- Prefer plain English and concrete effects to descriptions of compiler internals.
- Explain WebRacket-specific behavior and differences from Racket. Ordinary
  strings, lists, hashes, and vectors need no artificial lifetime assurances.
- State material limitations and guarantees near the affected feature. Avoid
  speculative claims, implementation jargon, and unrelated cautions.

## 2. Organize information where readers need it

- Keep installation requirements and tool setup in the Installation chapter.
  Refer to that chapter instead of repeating version requirements elsewhere.
- Introduce the ordinary build workflow before optional separate compilation.
  Explain development and deployment choices separately from the full command
  reference.
- Introduce concepts before examples that use them. Explain a default before
  asking readers to choose alternatives.
- Put workflow advice in section-level prose; keep predicate and accessor entries
  short. Explain cache maintenance with build options, and HTTP delivery with
  browser deployment.
- On long pages, include a local table of contents. Use section links instead of
  “above,” “below,” or assumptions about which page the reader opened.
- Use the top-level README for orientation and installation links. Keep benchmark
  receipts, investigation history, and compiler-maintenance commands in developer
  notes rather than the application user's workflow.

## 3. Begin with the operation, not a function name

- In a `@defproc`, `@defform`, or similar entry, start with an action such as
  **“Returns,” “Creates,” “Compiles,” “Loads,”** or **“Converts.”** The binding
  is the implicit subject.
- Avoid “This function ...” and “This procedure ...”.
- Outside signatures and code, avoid beginning a prose sentence with a lowercase
  Racket identifier. Introduce the purpose first and link the binding naturally.
- Refer to arguments by their documented names. Write “the `element` argument”
  when that makes a sentence easier to read.

**Before:**

> `--artifact-cache` stores library artifacts. `--jobs` changes parallelism.

**After:**

> To reuse compiled libraries between builds, choose a persistent directory
> with `--artifact-cache`. To change the number of compiler workers, use `--jobs`.

**Before:**

> This function returns a detached description of the rectangle.

**After, inside its reference entry:**

> Returns a description of the rectangle.

## 4. Use Racket's established terminology

- Prefer **function** to “procedure” in prose, **argument** for a supplied value,
  and **sub-form** for syntax. Preserve established API names such as
  `procedure-arity`.
- An **identifier** is not a variable or a symbol merely because it appears in
  source code. Distinguish a binding from its printed name.
- Use **list** for a Racket list and **sequence** only when appropriate.
- Use **library** for a user-facing library. Use **Racket module** or
  **Wasm module** when their distinction matters. Write **DrRacket**.
- Use **complete path** for the relevant Racket path concept.
- Distinguish the **host Racket** that runs the compiler from the generated
  **loader** that starts the application. Define **artifact** as a saved build
  result when introducing separate compilation.
- Keep **compiler worker**, **browser load concurrency**, **build cache**,
  **published dependency package**, and **browser HTTP cache** distinct.
- Define terms once with `@deftech` and link to them with `@tech` when useful.
  Avoid synonyms that imply a different feature or guarantee.

## 5. Document behavior rather than internal machinery

- Describe what users observe: which files are produced, which work is reused,
  what a function returns, or when an error is reported.
- Explain implementation details only when they help users choose an option,
  understand a limitation, or diagnose a problem.
- Prefer “Changing this option regenerates the loader and reuses the Wasm files”
  to internal cache-key or worker-protocol terminology.
- Do not describe ordinary Racket values as “detached,” “independent,” or
  “copied” unless storage sharing or copying changes observable behavior.
- Retain representation details that matter at the FFI boundary, such as a
  JavaScript object being wrapped rather than converted to a Racket value.
- State when an error occurs and its exception type when that type is specified.
  Distinguish compiler diagnostics from runtime exceptions.
- Keep measured facts separate from hypotheses. Successful compilation alone
  does not establish that the generated application works in a browser.

## 6. State resource lifetimes and cleanup exactly

For APIs involving ports, browser resources, event listeners, callbacks, or
external handles, answer the relevant questions:

1. What does the operation create or return?
2. Is storage shared or copied? Which references keep a resource reachable?
3. What closes, removes, cancels, or invalidates it?
4. What cleanup is automatic, and what must the application do?
5. What happens when cleanup is repeated or an operation is pending?

Do not use “the caller owns” as a substitute for these answers. Do not promise
immediate resource reclamation merely because a wrapper becomes unreachable.
Do not add cleanup explanations to ordinary value-returning functions.

For build files, distinguish private caches, published dependency packages,
and deployment output. For example:

> Removing private build caches causes later builds to repeat work. Preserve
> published dependency packages when their sources are unavailable, and keep
> the deployed loader together with the Wasm files it references.

For asynchronous operations, distinguish queued work from work already running.
Do not imply that stopping a loader queue cancels native Wasm compilation.

## 7. Make every reference entry technically accurate

- Document public import paths with `@defmodule` or `@declare-exporting`, including
  bindings re-exported from private implementations.
- Use the appropriate Scribble definition form, such as `@defproc`, `@defproc*`,
  `@defstruct*`, or `@defparam*`. Give each public binding one definition target.
- Match argument names, contracts, return types, optional keywords, and defaults
  to the source. Explain conditional behavior near the signature.
- State which compilation modes, targets, or browser capabilities a feature
  requires. Do not infer WebRacket support from an underlying browser API alone.
- For command-line options, verify accepted values, defaults, combinations,
  output paths, and effects on cached artifacts against the implementation.
- Use `@racket[...]`, `@racketmodname[...]`, and `@filepath{...}` appropriately.
  Add `for-label` imports for binding links.
- Use `@secref` and `@seclink` for sections, `@hyperlink` for external resources,
  and `@deftech`/`@tech` for terms.
- Use `@racketblock` or `@racketmod` for displayed source. Use `....` for omitted
  code, not `...`, which means repetition in Racket notation.
- Follow the additional Browser API entry rules in the documentation
  maintenance rules, including FFI signatures and MDN links.

## 8. Write examples for readers and verify them

- Start with a small, runnable example that demonstrates a useful effect.
  Include definitions and imports needed by later expressions.
- Use meaningful names and portable paths. Do not publish personal checkout,
  Downloads, or machine-specific Racket installation paths.
- Use normal installed commands, `webracket` or `raco webracket`, for application
  workflows. Repository verification tools belong in contributor instructions.
- Define any shell variable where it is used or link to its definition. Do not
  assume the reader opened another page first.
- Use module imports in module examples. Keep bootstrap examples module-free
  when that is the feature being documented.
- Keep the manual renderable without a browser session, sibling application
  checkouts, network downloads, or performance runs. Use portable evaluations
  for simple examples and identified recordings for browser output.
- When changing executable examples, check their actual output and behavior.
  A successful shell exit alone is insufficient. Use the repository verification
  runner for separate-compilation checks.
- Label recorded transcripts with their version and environment. Do not present
  an older recording as newly executed against the current release.

## 9. Be precise about performance and evidence

- Distinguish host expansion, Wasm code generation, assembly, linking, and
  publication from browser download, native compilation, initialization, and
  rendering. Build time and page startup time measure different work.
- Distinguish cold builds, unchanged builds, and builds after one module changes.
  Report fresh browser loads separately from repeat visits with cached resources.
- Give the application or benchmark, compiler revision, hardware, runtime/browser
  versions, network conditions, compression, concurrency, metric, samples, and
  units for numerical results.
- Present Web Easy and math-editor measurements as examples, not universal
  guarantees. Simulated network or CPU limits do not establish device performance.
- Explain which cache saves which work. Reusing compiled artifacts does not remove
  browser initialization, and a build with no compilations can still spend time
  validating inputs.
- Compare equivalent inputs. When comparing browser load limits, keep the Wasm
  files unchanged; when comparing compilation modes, identify payload differences.
- State the practical conclusion and qualify the uncertainty that affects it.
  Avoid investigation history and speculative explanations in user guidance.

## 10. Keep the manual maintainable

- Treat `.scrbl` files as the source for user-facing behavior. Generated HTML is
  an output, not the source of truth.
- Keep this guide for editorial rules, developer notes for measurements and
  investigations, and the README for orientation.
- Link related sections instead of repeating full option descriptions. Preserve
  stable Scribble tags and existing links.
- Read the current file before editing; documentation may be edited concurrently.
- Render locally into the ignored `html/` directory:

  ```sh
  raco scribble --htmls --dest html pkgs/webracket-doc/scribblings/webracket.scrbl
  ```

- Use the intended installed Racket. In an uninstalled checkout, make the
  repository's `pkgs` directory available through `PLTCOLLECTS` as needed.
- Run a grammar/spelling pass and inspect the rendered text, examples, tables,
  and links. Review build warnings and distinguish existing warnings from new ones.
- Run relevant example or regression checks when executable examples or documented
  behavior change; do not require unrelated application or benchmark runs for a
  prose-only edit.

### Review checklist

- [ ] The text addresses WebRacket users and describes verified behavior.
- [ ] Requirements match the Installation chapter and current support policy.
- [ ] Names, signatures, defaults, mode restrictions, and return values match source.
- [ ] Compiler workers, browser concurrency, and different caches are distinguished.
- [ ] Cleanup and invalidation claims say what happens and when.
- [ ] Examples are complete, portable, and checked where changed.
- [ ] Performance results have provenance, units, and useful limits.
- [ ] Scribble renders; new links and definition targets resolve.
- [ ] Spelling and grammar have been reviewed, including rendered prose.

See the [documentation maintenance rules](pkgs/webracket-doc/scribblings/AGENTS.md)
for the spelling command and additional reference-entry conventions.
