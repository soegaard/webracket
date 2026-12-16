# Four-way Scheme comparison

The [standalone report](index.html) records the December 16, 2026 run at
WebRacket `e3d03c947`. Open the file locally. **Download samples** exports
the raw measurements embedded in the page.

The main comparison uses three fresh processes for each program and compiler.
Each process runs 36 checked batches. Early time pools batches 3–5 and sustained
time pools batches 25–36. Each program contributes the median of its samples
to the total. Time change is 100 × (sustained / early − 1). Negative values
mean less elapsed time. The separate speed comparison with the selected
baseline uses 100 × (baseline / measured − 1).

- [Comparison](comparison.csv) includes per-program results and totals. The
  original five-batch runs supply the original execution, first-five, build,
  V8 compilation, size and allocation columns.
- [Batch timings](batches.csv) give the median across processes at each batch.
- [Round timings](rounds.csv) give the two medians within each process.
- [V8 controls](control.jsonl) cover four Hoot programs under three V8 modes.
  The [exploratory run](optimized.jsonl) for Hoot’s `lattice2` overlapped
  build preparation and the first 17 regular processes. Those 17 processes
  were rerun after round three. Only their replacements enter the comparison.
  Neither diagnostic contributes to the timing totals.

## Reproducing the sustained measurements

Use the [suite dependencies](../README.md), the repository-local Hoot
wrapper, and Chez Scheme as `scheme` on PATH. The archived runner checks
the measured versions of Racket CS, Chez Scheme, Node and Guile. The Chez
preamble supplies Scheme names and local definitions inside `cond` without
changing the workload bodies.

Run from the repository root. The scripts use a fresh directory under
`local/closure-benchmarks` for generated modules, receipts and screenshots.

```sh
export PATH="/Applications/Racket v9.3.0.2/bin:$PATH"
R="$(command -v racket)"
mkdir -p local/closure-benchmarks
T="$(mktemp -d local/closure-benchmarks/four-way-XXXXXXXX)"
cp benchmarks/closures/four-way-86/reproduce/* "$T/"
mkdir "$T/work"
python3 tools/verify-separate.py tests --racket "$R" "$T/long-build.rkt"
python3 "$T/prepare-chez.py"
python3 "$T/long-run.py" "$R"
python3 "$T/control.py" chudnovsky lists string-grow paraffins
```

The runner writes `long.jsonl` and resumes completed processes if interrupted.
The optional last command writes `control.jsonl`. To check the saved HTML
with the repository-local Playwright installation and Google Chrome on macOS,
run the following in the same shell.

```sh
node "$T/check.cjs" benchmarks/closures/four-way-86/index.html
```
