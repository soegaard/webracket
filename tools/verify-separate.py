#!/usr/bin/env python3
"""Run separate-compilation checks without temporary shell wrappers.

Start with `tests FILE ...` or `build SOURCE`, then run `tests --suite full`
when a compiler fix is stable. Browser execution is a separate command so only
the browser subcommand needs a reusable browser approval. For that approval,
invoke `python3` with this script's absolute path and then `browser`, without
shell redirection or a temporary wrapper, so the rule is checkout-specific.
All runner outputs and caches live in local/verify-separate. Existing compiler
fingerprints and Racket's compilation manager decide whether caches are valid.
The regression suites retain their own cold-cache and source-free checks.

Examples (from the repository root):
  python3 tools/verify-separate.py tests test/test-expansion-artifact-validation.rkt
  python3 tools/verify-separate.py tests --suite focused --racket /path/to/racket
  python3 tools/verify-separate.py build test/separate-modules/main.rkt --browser
  python3 tools/verify-separate.py browser local/.../browser-cases.json
  python3 tools/verify-separate.py web-easy-startup --racket /path/to/racket

Use --racket (or WEBRACKET_TEST_RACKET) to select the installed Racket version.
Use --fresh for an isolated cache; it never deletes previous runs. To reuse that
build cache, pass its printed path back with --cache. Editor integration remains
an explicit `build` invocation with its own --project-root and --prefix.
"""

import argparse
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time


REPO = Path(__file__).resolve().parent.parent
LOCAL = REPO / "local"
WORK = LOCAL / "verify-separate"
SUITES = {
    "parallel": ["test/test-build-task.rkt", "test/test-expansion-worker-pool.rkt",
                 "test/test-module-worker-pool.rkt", "test/test-module-thread-pool.rkt",
                 "test/test-parallel-expansion.rkt", "test/test-parallel-wasm.rkt",
                 "pkgs/webracket-lib/compiler/cli-lib.rkt"],
    "focused": [
        "test/test-host-reexport-ownership.rkt",
        "test/test-submodule-artifacts.rkt",
        "pkgs/webracket-lib/compiler/expansion-artifact.rkt",
    ],
    "providers": [
        "test/test-browser-wrapper-identity.rkt",
        "test/test-domrect-artifacts.rkt",
        "test/test-element-prefix-artifacts.rkt",
        "test/test-separate-ffi-binding.rkt",
        "test/test-file-permission-artifacts.rkt",
        "test/test-flvector-artifacts.rkt",
        "test/test-separate-format-provider.rkt",
        "test/test-native-runtime-discovery.rkt",
        "test/test-phase-provider-substitutions.rkt",
        "test/test-generated-import-ownership.rkt",
        "test/test-mixed-phase-providers.rkt",
        "test/test-provider-submodule-identity.rkt",
        "test/test-native-reexports.rkt",
        "test/test-repaired-phase-imports.rkt",
        "test/test-contract-provider-imports.rkt",
    ],
    "interfaces": [
        "test/test-module-interface.rkt",
        "test/test-literal-startup-thunks.rkt",
        "test/test-literal-startup-artifacts.rkt",
        "test/test-startup-binding-roles.rkt",
        "test/test-startup-binding-roles-artifacts.rkt",
        "pkgs/webracket-lib/compiler/runtime-wasm/initializer-splitting.rkt",
        "test/test-initializer-splitting.rkt",
        "test/test-initializer-splitting-artifacts.rkt",
        "test/test-safari-loader.rkt",
        "test/test-browser-module-loader.rkt",
        "test/test-import-ownership.rkt",
        "pkgs/webracket-lib/compiler/compile-module.rkt",
        "test/test-provider-require-phases.rkt",
        "test/test-expansion-artifact-validation.rkt",
        "test/test-artifact-recovery.rkt",
        "test/test-module-artifacts.rkt",
        "test/test-handler-normalization.rkt",
        "pkgs/webracket-lib/compiler/webify/module-extractor-spike.rkt",
        "test/test-phase-artifacts.rkt",
        "test/test-expansion-artifacts.rkt",
        "test/test-build-modules.rkt",
        "test/test-module-cli.rkt",
    ],
    "discovery": ["test/test-installed-modules.rkt", "test/test-missing-artifacts.rkt"],
}


# save : Path, object -> None
#   Write a complete receipt without leaving a partially written JSON file.
def save(path, value):
    temporary = path.with_suffix(path.suffix + ".tmp")
    temporary.write_text(json.dumps(value, indent=2) + "\n")
    temporary.replace(path)


# local_path : str | Path -> Path
#   Restrict runner writes and browser inputs to the repository's local directory.
def local_path(value):
    path = Path(value).resolve()
    if not path.is_relative_to(LOCAL.resolve()):
        raise ValueError(f"expected a path under {LOCAL}: {path}")
    return path


# executable : str -> str
#   Select an installed tool without depending on a sibling source checkout.
def executable(name):
    found = shutil.which(name)
    if not found:
        raise ValueError(f"executable not found: {name}")
    return str(Path(found).resolve())


# stop : Popen -> None
#   Stop only this runner's child process group, including compiler subprocesses.
def stop(process):
    try:
        os.killpg(process.pid, signal.SIGTERM)
    except ProcessLookupError:
        return
    try:
        process.wait(timeout=5)
    except subprocess.TimeoutExpired:
        pass
    # The direct child can exit before its descendants do.
    try:
        os.killpg(process.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    process.wait()


# invoke : Path, str, list[str], dict, float, [bool] -> tuple[dict, str, str]
#   Save commands, output, timing, and failure status; clean up on interruption.
#   Memory profiling is disabled by default.
def invoke(run, label, command, env, timeout, profile_memory=False):
    stdout = run / f"{label}.stdout.log"
    stderr = run / f"{label}.stderr.log"
    receipt = {
        "command": command, "cwd": str(REPO),
        "environment": {k: env.get(k) for k in
                        ("PATH", "PLTCOLLECTS", "PLTCOMPILEDROOTS", "WEBRACKET_COMPILE_SERVER", "WEBRACKET_TEST_JOBS",
                         "WEBRACKET_TEST_WASM_WORKER_BACKEND")},
        "stdout": str(stdout), "stderr": str(stderr), "status": "running",
    }
    save(run / f"{label}.json", receipt)
    print(f"RUN {label}\n  log: {stdout}", flush=True)
    started = time.monotonic()
    process = None
    next_progress = 30
    samples = []
    next_sample = 0
    try:
        with stdout.open("w") as out, stderr.open("w") as err:
            process = subprocess.Popen(command, cwd=REPO, env=env, stdout=out,
                                       stderr=err, start_new_session=True)
            while process.poll() is None:
                elapsed = time.monotonic() - started
                if profile_memory and elapsed >= next_sample:
                    samples.append(process_memory(process.pid, elapsed))
                    next_sample = elapsed + 1
                if elapsed >= timeout:
                    raise TimeoutError(f"{label} exceeded {timeout:g} seconds")
                if elapsed >= next_progress:
                    print(f"  {label}: running, {elapsed:.0f}s", flush=True)
                    next_progress += 30
                time.sleep(0.2)
        receipt.update(exitCode=process.returncode, status="finished")
    except BaseException as error:
        if process is not None:
            stop(process)
        receipt.update(status="interrupted" if isinstance(error, KeyboardInterrupt) else "error",
                       error=str(error), exitCode=process.returncode if process else None)
        raise
    finally:
        receipt["elapsedSeconds"] = time.monotonic() - started
        if profile_memory:
            receipt["memory"] = {
                "method": "sum of coordinator and descendant RSS; shared pages may be counted more than once",
                "sampleIntervalSeconds": 1,
                "peakAggregateRssKiB": max((s["rssKiB"] for s in samples), default=0),
                "peakProcesses": max((s["processes"] for s in samples), default=0),
                "samples": samples,
            }
        save(run / f"{label}.json", receipt)
    out, err = stdout.read_text(errors="replace"), stderr.read_text(errors="replace")
    if receipt["exitCode"] != 0:
        print((out + err)[-6000:], file=sys.stderr)
        raise ValueError(f"{label}: exit {receipt['exitCode']}; see saved logs")
    return receipt, out, err


# process_memory : int, float -> dict
#   Sample the whole build tree, including workers and their Wasm assemblers.
def process_memory(root, elapsed):
    rows = subprocess.check_output(["ps", "-axo", "pid=,ppid=,rss="], text=True)
    records = [tuple(map(int, row.split())) for row in rows.splitlines() if row.strip()]
    descendants = {root}
    while True:
        expanded = descendants | {pid for pid, parent, _ in records if parent in descendants}
        if expanded == descendants:
            break
        descendants = expanded
    return {"seconds": elapsed,
            "rssKiB": sum(rss for pid, _, rss in records if pid in descendants),
            "processes": sum(pid in descendants for pid, _, _ in records)}


# racket_environment : Namespace, Path -> tuple[str, dict]
#   Reuse host bytecode while keeping all new cache writes in local/.
def racket_environment(args, run):
    racket = executable(args.racket)
    version = subprocess.check_output([racket, "--version"], text=True).strip()
    key = hashlib.sha256((racket + version).encode()).hexdigest()[:16]
    cache = run / "host-cache" if args.fresh else WORK / "host-cache" / key
    local_path(cache).mkdir(parents=True, exist_ok=True)
    env = os.environ.copy()
    env.update(PATH=str(Path(racket).parent) + os.pathsep + env.get("PATH", ""),
               PLTCOLLECTS=str(REPO / "pkgs") + os.pathsep,
               PLTCOMPILEDROOTS=str(cache) + os.pathsep,
               WEBRACKET_COMPILE_SERVER="0")
    save(run / "toolchain.json", {"racket": racket, "version": version, "hostCache": str(cache)})
    return racket, env


# browser_cases : Path -> list[dict]
#   Normalize the result formats already produced by the separate-module tests.
def browser_cases(source):
    data = json.loads(local_path(source).read_text())
    if isinstance(data, list):
        entries = data
    elif "browsers" in data:
        entries = data["browsers"]
    elif "browser" in data:
        entries = [{"result": data["browser"], "expected": data["expectedBrowser"]}]
    else:
        entries = []
    cases = []
    for index, entry in enumerate(entries):
        result = entry.get("result", entry)
        host = local_path(result["host"])
        expected = entry["expected"]
        count = entry.get("wasmRequests", entry.get("count"))
        if count is None:
            modules = result.get("interfaces", result.get("modules"))
            if not isinstance(modules, list):
                raise ValueError(f"missing expected Wasm count in {source}")
            count = 1 + len(modules)
        if not host.is_file() or host.suffix != ".html":
            raise ValueError(f"missing browser fixture: {host}")
        if not isinstance(expected, list) or not expected or not all(isinstance(v, str) for v in expected):
            raise ValueError(f"missing exact expected browser messages in {source}")
        if type(count) is not int or count <= 0:
            raise ValueError(f"invalid expected Wasm count in {source}")
        actions = entry.get("actions", [])
        if not isinstance(actions, list) or any(
                not isinstance(action, dict) or action.get("action") not in
                ("count", "text", "value", "attribute", "fill", "press", "type") or
                not isinstance(action.get("selector"), str) or "expected" not in action
                or (action.get("action") == "attribute" and not isinstance(action.get("name"), str))
                for action in actions):
            raise ValueError(f"invalid browser actions in {source}")
        cases.append({"case": entry.get("case", f"{source.parent.name}-{index}"),
                      "host": str(host), "expected": expected, "wasmRequests": count,
                      "source": str(source), "actions": actions})
    return cases


# tests : Namespace, Path -> dict
#   Stop on the first failing suite and require a positive RackUnit result count.
def tests(args, run):
    files = list(args.files)
    suites = list(SUITES) if args.suite == "full" else [args.suite] if args.suite else []
    for suite in suites:
        files.extend(SUITES[suite])
    if not files:
        raise ValueError("select test files or --suite; broad suites are never implicit")
    racket, env = racket_environment(args, run)
    if args.jobs is not None:
        env["WEBRACKET_TEST_JOBS"] = str(args.jobs)
    if args.wasm_worker_backend is not None:
        env["WEBRACKET_TEST_WASM_WORKER_BACKEND"] = args.wasm_worker_backend
    results, browsers = [], []
    for index, filename in enumerate(dict.fromkeys(files)):
        source = Path(filename).resolve()
        if not source.is_relative_to(REPO) or not source.is_file() or source.suffix != ".rkt":
            raise ValueError(f"expected a repository Racket test file: {source}")
        label = f"{index:02d}-{source.stem}"
        receipt, out, err = invoke(run, label, [racket, "-y", "-l", "raco", "--", "test", str(source)], env, args.timeout)
        transcript = out + "\n" + err
        counts = re.findall(r"^(\d+) tests? passed\s*$", transcript, re.M)
        failed = re.search(r"^(?:FAILURE|ERROR)\s*$|^\d+/\d+ test failures", transcript, re.M)
        if failed or not counts or sum(map(int, counts)) == 0:
            raise ValueError(f"{label}: no clean, nonempty RackUnit result; inspect {receipt['stdout']} and {receipt['stderr']}")
        count = sum(map(int, counts))
        results.append({"file": str(source), "passed": count, "elapsedSeconds": receipt["elapsedSeconds"]})
        for match in re.finditer(r"(?:RESULTS |results: )(/[^\n]+/results\.json)\s*$", transcript, re.M):
            browsers.extend(browser_cases(Path(match[1])))
        print(f"PASS {source.name}: {count} tests, {receipt['elapsedSeconds']:.2f}s", flush=True)
        save(run / "browser-cases.json", browsers)
    return {"passed": True, "workerLimit": args.jobs, "wasmWorkerBackend": args.wasm_worker_backend,
            "testsPassed": sum(r["passed"] for r in results), "tests": results,
            "browserCases": str(run / "browser-cases.json"), "browserChecksPending": len(browsers)}


# build : Namespace, Path -> dict
#   Run the normal CLI with persistent artifact/output directories or fresh ones.
def build(args, run):
    source = Path(args.source).resolve()
    project = Path(args.project_root).resolve() if args.project_root else source.parent
    if not source.is_file() or not source.is_relative_to(project):
        raise ValueError("source must be a file inside --project-root")
    racket, env = racket_environment(args, run)
    roots = [project, *(Path(p).resolve() for p in args.collection_root), REPO / "pkgs"]
    env["PLTCOLLECTS"] = os.pathsep.join(map(str, roots)) + os.pathsep
    key = hashlib.sha256(json.dumps([str(source), str(project), list(map(str, roots)),
                                    args.prefix, args.browser, racket]).encode()).hexdigest()[:20]
    cache = local_path(args.cache) if args.cache else run / "build-cache" if args.fresh else WORK / "build-cache" / key
    cache.mkdir(parents=True, exist_ok=True)
    dest = cache / "output"
    command = [racket, "-y", str(REPO / "webracket.rkt"), "--separate-modules",
               "--project-root", str(project), "--prefix", args.prefix,
               "--artifact-cache", str(cache / "artifacts"), "--dest", str(dest),
               "--strip-wasm-names", "--timings", "--jobs", str(args.jobs)]
    if args.wasm_worker_backend is not None:
        command.extend(["--wasm-worker-backend", args.wasm_worker_backend])
    if args.browser:
        command.append("--browser")
    if args.browser_load_concurrency is not None:
        command.extend(["--browser-load-concurrency", str(args.browser_load_concurrency)])
    command.append(str(source))
    print(f"Build cache: {cache}", flush=True)
    receipt, _, _ = invoke(run, "build", command, env, args.timeout, args.profile_memory)
    manifest = dest / "build.json"
    data = json.loads(manifest.read_text())
    host = local_path(data["host"])
    if not host.is_file():
        raise ValueError(f"build did not publish its loader: {host}")
    save(run / "build-result.json", data)
    return {"passed": True, "buildCompleted": True, "runtimeChecked": False,
            "elapsedSeconds": receipt["elapsedSeconds"], "buildCache": str(cache),
            "manifest": str(manifest), "host": str(host),
            "memory": {k: v for k, v in receipt.get("memory", {}).items() if k != "samples"},
            "metrics": {k: v for k, v in data.items() if k.endswith("Milliseconds") or k.endswith("Bytes") or
                        k in ("expansions", "recoveries", "compilations", "assemblies", "links",
                              "jobs", "browserLoadConcurrency", "workerBackend", "workerProcesses", "workerThreads", "peakWorkers",
                              "expansionWorkerProcesses", "peakExpansionWorkers")}}


# web_easy_startup : Namespace, Path -> dict
#   Build or relink a startup sample without launching a browser.
def web_easy_startup(args, run):
    racket, env = racket_environment(args, run)
    basename = "example-browser-startup" + ("-workspace" if args.fixture == "workspace" else "")
    source = REPO / "lib/web-easy/smoke" / (basename + ".rkt")
    dest = run / "startup"
    dest.mkdir()
    artifact_inputs = None
    module_build = None
    command = [racket, "-y", str(REPO / "webracket.rkt"), "--browser", "--dest", str(dest)]
    mode = "ordinary-browser-default-split"
    if args.compilation == "separate":
        mode = "separate-modules-browser"
        key = hashlib.sha256(json.dumps([str(source), racket]).encode()).hexdigest()[:20]
        cache = run / "artifact-cache" if args.fresh else WORK / "startup-artifact-cache" / key
        command.extend(["--separate-modules", "--project-root", str(source.parent),
                        "--prefix", "startup-" + args.fixture, "--artifact-cache", str(cache),
                        "--jobs", str(args.jobs)])
        if args.browser_load_concurrency is not None:
            command.extend(["--browser-load-concurrency", str(args.browser_load_concurrency)])
    command.append(str(source))
    if args.link_from:
        if args.compilation != "separate":
            raise ValueError("--link-from requires --compilation separate")
        original = json.loads(local_path(args.link_from).read_text())
        if (original.get("kind") != "web-easy-startup" or
                original["delivery"]["fixture"] != args.fixture or
                original["build"]["mode"] != mode):
            raise ValueError("--link-from must name the same separate startup fixture")
        artifact_inputs = original["build"].get("artifactInputs") or original["build"]["moduleBuild"]
        command = [racket, "-y", str(REPO / "pkgs/webracket-lib/compiler/link-modules.rkt"),
                   "--root", artifact_inputs["root"], "--runtime", artifact_inputs["core"],
                   "--dest", str(dest)]
        if args.browser_load_concurrency is not None:
            command.extend(["--browser-load-concurrency", str(args.browser_load_concurrency)])
        command.extend(artifact_inputs["interfaces"])
    receipt, _, _ = invoke(run, "startup-build", command, env, args.timeout)
    host = dest / (basename + ".html")
    if args.link_from:
        (dest / "main.html").rename(host)
    elif args.compilation == "separate":
        module_build = json.loads((dest / "build.json").read_text())
    if not host.is_file():
        raise ValueError(f"missing startup sample: {host}")
    cases = run / "browser-cases.json"
    fixture_inputs = source.read_bytes()
    fixture_inputs += (source.parent / "startup-spans.rkt").read_bytes()
    if args.fixture == "workspace":
        fixture_inputs += (source.parent / "smoke-capsule-parity-workspace.rkt").read_bytes()
    fixture_hash = hashlib.sha256(fixture_inputs).hexdigest()
    if args.link_from and original["fixtureSha256"] != fixture_hash:
        raise ValueError("startup fixture changed since the artifact build")
    save(cases, {"kind": "web-easy-startup", "host": str(host), "samples": args.samples,
                 "warmupLoads": args.warmups, "fixtureSha256": fixture_hash,
                 "delivery": {"fixture": args.fixture, "network": args.network,
                              "compression": args.compression, "cache": args.cache_policy,
                              "cpuSlowdown": args.cpu_slowdown, "phaseTiming": args.phase_timing,
                              "startupProfile": args.startup_profile, "trace": args.trace_startup},
                 "build": {"mode": mode, "racket": racket,
                           "compilerCommit": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=REPO, text=True).strip(),
                           "elapsedSeconds": receipt["elapsedSeconds"],
                           "moduleBuild": module_build, "artifactInputs": artifact_inputs,
                           "linkOnly": json.loads((dest / "link.json").read_text()) if args.link_from else None}})
    return {"passed": True, "buildCompleted": True, "runtimeChecked": False,
            "browserCases": str(cases), "host": str(host), "elapsedSeconds": receipt["elapsedSeconds"]}


# startup_browser : Namespace, Path, Path -> dict
#   Run the repeatable startup benchmark separately from functional dashboards.
def startup_browser(args, run, manifest):
    if args.engine != "chromium":
        expected = json.loads(manifest.read_text())
        if not expected.get("deployment") or expected["delivery"]["fixture"] != "tiny":
            raise ValueError("native browser deployment checks require a prepared tiny startup fixture")
        receipt, out, err = invoke(run, "deployment-browser", [executable("node"),
            str(REPO / "test/check-deployment-browser.mjs"), str(manifest), args.engine],
            os.environ.copy(), args.timeout)
        data = json.loads(out)
        if err or not data.get("passed"):
            raise ValueError("deployment browser check failed; inspect saved receipts")
        save(run / "browser-results.json", data)
        return {"passed": True, "browserChecksPassed": 1, "results": str(run / "browser-results.json"),
                "elapsedSeconds": receipt["elapsedSeconds"]}
    if args.case:
        raise ValueError("the startup benchmark cannot select individual cases")
    result = run / "startup-results.json"
    baseline = str(local_path(args.startup_baseline)) if args.startup_baseline else ""
    percentage = str(args.startup_regression_pct) if args.startup_regression_pct is not None else ""
    receipt, _, _ = invoke(run, "startup-browser", [executable("node"),
        str(REPO / "lib/web-easy/smoke/benchmark-startup.mjs"), str(manifest), str(result),
        baseline, percentage], os.environ.copy(), args.timeout)
    data = json.loads(result.read_text())
    expected = json.loads(manifest.read_text())
    if (data.get("passed") is not True or any(
            len(data["samples"][mode]) != expected["samples"] for mode in ("cold", "warm")) or
            len(data["samples"]["warmup"]) != expected["warmupLoads"]):
        raise ValueError(f"startup benchmark result mismatch: {result}")
    return {"passed": True, "startupBenchmark": str(result), "statistics": data["statistics"],
            "comparison": data.get("comparison"), "elapsedSeconds": receipt["elapsedSeconds"]}


# deployment : Namespace, Path -> dict
#   Prepare copied public startup artifacts, checking reuse without compiler inputs.
def deployment(args, run):
    racket, env = racket_environment(args, run)
    original = json.loads(local_path(args.manifest).read_text())
    if original.get("kind") != "web-easy-startup":
        raise ValueError("deployment requires a web-easy-startup manifest")
    host = local_path(original["host"])
    dest = run / "deployment"
    prepare = [racket, "-y", str(REPO / "pkgs/webracket-lib/deployment/prepare.rkt"),
               "--dest", str(dest), "--quality", str(args.quality)]
    first_receipt, out, _ = invoke(run, "prepare", [*prepare, str(host)], env, args.timeout)
    first = json.loads(out)
    public = run / "public-input"
    public.mkdir()
    index = json.loads((dest / "deployment.json").read_text())
    for entry in index["files"]:
        target = public / entry["url"]
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(dest / entry["identity"]["object"], target)
    copied_host = public / index["entry"]
    if args.capture_console:
        # Instrument the test HTML before compression; never rewrite compressed HTTP bodies.
        _, script, _ = invoke(run, "capture-script", [executable("node"), "--input-type=module", "-e",
            "import {captureConsoleScript} from './test/webdriver-browser.mjs'; process.stdout.write(captureConsoleScript);"],
            env, args.timeout)
        text = copied_host.read_text()
        text, count = re.subn(r"<head[^>]*>", lambda match: match[0] + script, text, count=1, flags=re.I)
        if count != 1:
            raise ValueError("missing HTML head for browser console capture")
        copied_host.write_text(text)
    # This invocation sees only copied HTML/Wasm, with no build.json, .wri, source, or artifact cache.
    source_free_receipt, out, _ = invoke(run, "source-free-prepare", [*prepare, str(copied_host)], env, args.timeout)
    source_free = json.loads(out)
    expected_changed = 1 if args.capture_console else 0
    if source_free["compressed"] != expected_changed:
        raise ValueError("source-free preparation unexpectedly recompressed unchanged Wasm")
    before = {str(file.relative_to(dest)): (file.stat().st_mtime_ns, hashlib.sha256(file.read_bytes()).hexdigest())
              for file in dest.rglob("*") if file.is_file()}
    noop_receipt, out, _ = invoke(run, "no-op-prepare", [*prepare, str(copied_host)], env, args.timeout)
    noop = json.loads(out)
    after = {str(file.relative_to(dest)): (file.stat().st_mtime_ns, hashlib.sha256(file.read_bytes()).hexdigest())
             for file in dest.rglob("*") if file.is_file()}
    if noop["compressed"] != 0 or noop["published"] or before != after:
        raise ValueError("no-op preparation changed the deployment")
    result = {"initial": first, "sourceFree": source_free, "noop": noop,
              "wallSeconds": {"initial": first_receipt["elapsedSeconds"],
                              "sourceFree": source_free_receipt["elapsedSeconds"], "noop": noop_receipt["elapsedSeconds"]}}
    save(run / "preparation-results.json", result)
    original["host"] = str(copied_host)
    original["deployment"] = {"directory": str(dest), "racket": racket, "captureConsole": args.capture_console}
    if args.tls:
        tls = run / "tls"
        tls.mkdir()
        cert, key = tls / "certificate.pem", tls / "key.pem"
        invoke(run, "test-certificate", [executable("openssl"), "req", "-x509", "-newkey", "rsa:2048",
            "-nodes", "-keyout", str(key), "-out", str(cert), "-days", "1", "-subj", "/CN=localhost",
            "-addext", "subjectAltName=IP:127.0.0.1,DNS:localhost"], env, args.timeout)
        original["deployment"].update(certificate=str(cert), key=str(key))
    original["preparation"] = result
    original["delivery"]["compression"] = args.compression
    original["delivery"]["cache"] = "immutable-wasm"
    original["delivery"]["network"] = args.network
    cases = run / "browser-cases.json"
    save(cases, original)
    return {"passed": True, "browserCases": str(cases), "preparation": result}


# browser : Namespace, Path -> dict
#   Batch exact-output browser checks without compiling or accepting shell commands.
def browser(args, run):
    sources = [local_path(source) for source in args.results]
    startup = [source for source in sources if isinstance(data := json.loads(source.read_text()), dict)
               and data.get("kind") == "web-easy-startup"]
    if startup:
        if len(sources) != 1:
            raise ValueError("run the startup benchmark separately from other browser batches")
        return startup_browser(args, run, startup[0])
    if args.startup_baseline or args.startup_regression_pct is not None:
        raise ValueError("startup baseline options require a web-easy-startup manifest")
    cases = [case for source in args.results for case in browser_cases(Path(source).resolve())]
    if args.case:
        cases = [case for case in cases if case["case"] in args.case]
        missing = set(args.case) - {case["case"] for case in cases}
        if missing:
            raise ValueError(f"unknown browser cases: {sorted(missing)}")
    if not cases:
        raise ValueError("no browser checks selected")
    if args.startup_profile and args.engine != "chromium":
        raise ValueError("generic startup profiling currently requires Chromium")
    node = executable("node")
    results = []
    for index, case in enumerate(cases):
        diagnostic = {"startupProfile": args.startup_profile,
                      "tracePath": str(run / f"{index:02d}-startup-trace.json") if args.trace_startup else None}
        receipt, out, err = invoke(run, f"{index:02d}-browser", [node, str(REPO / "test/check-separate-modules-browser.mjs"),
            case["host"], json.dumps(case["expected"]), str(case["wasmRequests"]),
            json.dumps(case["actions"]), args.engine, json.dumps(diagnostic)], os.environ.copy(), args.timeout)
        data = json.loads(out)
        requests = data.get("wasmRequests", [])
        if (err or data.get("passed") is not True or
                data.get("messages") != ["WebRacket browser runtime starting", *case["expected"]] or
                len(data.get("actions", [])) != len(case["actions"]) or
                len(requests) != case["wasmRequests"] or any(r["status"] != 200 for r in requests)):
            raise ValueError(f"browser result mismatch for {case['case']}; inspect {receipt['stdout']}")
        results.append({**case, "result": data, "elapsedSeconds": receipt["elapsedSeconds"]})
        save(run / "browser-results.json", results)
        print(f"PASS {case['case']}: {len(requests)} Wasm responses, exact output", flush=True)
    return {"passed": True, "browserChecksPassed": len(results), "results": str(run / "browser-results.json")}


# interrupted : int, frame -> None
#   Route termination through the normal child cleanup and receipt-writing path.
def interrupted(_signum, _frame):
    raise KeyboardInterrupt


# main : -> int
#   Keep permissions for browser execution separate from compilation and testing.
def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(dest="action", required=True)
    for name in ("tests", "build", "web-easy-startup", "deployment"):
        command = commands.add_parser(name)
        command.add_argument("--racket", default=os.environ.get("WEBRACKET_TEST_RACKET", "racket"))
        command.add_argument("--fresh", action="store_true", help="use new caches without deleting old runs")
        command.add_argument("--timeout", type=float, default=1800, help="seconds per subprocess (default: 1800)")
        if name not in ("web-easy-startup", "deployment"):
            command.add_argument("--wasm-worker-backend", choices=["processes", "threads"],
                                 help="Wasm worker backend; expansion continues to use processes")
        if name == "tests":
            command.add_argument("files", nargs="*")
            command.add_argument("--suite", choices=[*SUITES, "full"], help="full means the separate-compilation suites, not every repository test")
            command.add_argument("--jobs", type=int, help="worker limit for graph builds through the source-isolation test driver")
        elif name == "web-easy-startup":
            command.add_argument("--browser-load-concurrency", type=int, help="separate browser loader limit (default: 4)")
            command.add_argument("--link-from", help="relink the same Wasm artifacts from a startup manifest; no source compilation")
            command.add_argument("--compilation", choices=["ordinary", "separate"], default="ordinary",
                                 help="ordinary split runtime or independently compiled modules")
            command.add_argument("--jobs", type=int, default=1, help="separate build worker limit; does not affect browser execution")
            command.add_argument("--samples", type=int, default=5, help="measured navigations per cold/warm condition (minimum: 3)")
            command.add_argument("--warmups", type=int, default=2, help="unmeasured navigations before warm samples (minimum: 1)")
            command.add_argument("--fixture", choices=["tiny", "workspace"], default="tiny")
            command.add_argument("--network", choices=["loopback", "broadband", "constrained"], default="loopback")
            command.add_argument("--compression", choices=["identity", "br"], default="identity")
            command.add_argument("--cache-policy", choices=["revalidate", "immutable-wasm"], default="revalidate")
            command.add_argument("--cpu-slowdown", type=float, default=1)
            command.add_argument("--phase-timing", action="store_true", help="observe native Wasm API waits; run an uninstrumented control too")
            command.add_argument("--startup-profile", action="store_true", help="enable loader and Web Easy startup spans at page load")
            command.add_argument("--trace-startup", action="store_true", help="capture separate cold/warm Chromium traces; requires --startup-profile")
        elif name == "deployment":
            command.add_argument("manifest", help="startup build manifest under local/")
            command.add_argument("--quality", type=int, default=11)
            command.add_argument("--compression", choices=["identity", "br"], default="br")
            command.add_argument("--network", choices=["loopback", "broadband", "constrained"], default="broadband")
            command.add_argument("--capture-console", action="store_true", help="prepare instrumented HTML for native browser checks")
            command.add_argument("--tls", action="store_true", help="generate a local test certificate; browser checks explicitly accept it")
        else:
            command.add_argument("--browser-load-concurrency", type=int, help="separate browser loader limit (default: 4)")
            command.add_argument("source")
            command.add_argument("--project-root")
            command.add_argument("--prefix", default="app")
            command.add_argument("--browser", action="store_true")
            command.add_argument("--collection-root", action="append", default=[])
            command.add_argument("--cache", help="reuse a build-cache directory under local/; incompatible with --fresh")
            command.add_argument("--jobs", type=int, default=1, help="maximum workers per expansion or Wasm stage (default: 1)")
            command.add_argument("--profile-memory", action="store_true", help="sample process-tree RSS once per second")
    command = commands.add_parser("browser")
    command.add_argument("results", nargs="+", help="test results.json or browser-cases.json under local/")
    command.add_argument("--case", action="append", help="run only named cases (repeatable)")
    command.add_argument("--engine", choices=["chromium", "safari", "firefox"], default="chromium",
                         help="Chromium via Playwright, or installed Safari/Firefox via WebDriver")
    command.add_argument("--timeout", type=float, default=60)
    command.add_argument("--startup-profile", action="store_true", help="collect startup spans for generic Chromium cases")
    command.add_argument("--trace-startup", action="store_true", help="save a Chromium trace for each generic case; requires --startup-profile")
    command.add_argument("--startup-baseline", help="compare a startup benchmark with a successful local startup-results.json")
    command.add_argument("--startup-regression-pct", type=float, help="explicit allowed increase in cold and warm medians")
    args = parser.parse_args()
    limit = getattr(args, "browser_load_concurrency", None)
    if getattr(args, "trace_startup", False) and not args.startup_profile:
        parser.error("--trace-startup requires --startup-profile")
    if limit is not None and not 1 <= limit <= 9007199254740991:
        parser.error("--browser-load-concurrency must be a positive JavaScript-safe integer")
    if limit is not None and args.action == "web-easy-startup" and args.compilation != "separate":
        parser.error("--browser-load-concurrency requires --compilation separate")
    if args.timeout <= 0:
        parser.error("--timeout must be positive")
    if getattr(args, "jobs", None) is not None and args.jobs <= 0:
        parser.error("--jobs must be positive")
    if getattr(args, "cache", None) and args.fresh:
        parser.error("--cache and --fresh cannot be combined")
    if getattr(args, "samples", 3) < 3 or getattr(args, "warmups", 1) < 1:
        parser.error("startup benchmarks require at least three samples and one warmup")
    if not 1 <= getattr(args, "cpu_slowdown", 1) < float("inf"):
        parser.error("--cpu-slowdown must be finite and at least 1")
    if args.action == "browser":
        if bool(args.startup_baseline) != (args.startup_regression_pct is not None):
            parser.error("--startup-baseline and --startup-regression-pct must be specified together")
        if args.startup_regression_pct is not None and not 0 <= args.startup_regression_pct < float("inf"):
            parser.error("--startup-regression-pct must be finite and nonnegative")
    runs = local_path(WORK / "runs")
    runs.mkdir(parents=True, exist_ok=True)
    run = Path(tempfile.mkdtemp(prefix=datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%S-") + args.action + "-", dir=runs))
    print(f"Receipts: {run}", flush=True)
    signal.signal(signal.SIGTERM, interrupted)
    started = time.monotonic()
    result = {"passed": False, "action": args.action, "receiptDirectory": str(run)}
    status = 1
    try:
        result.update({"tests": tests, "build": build, "browser": browser,
                       "web-easy-startup": web_easy_startup, "deployment": deployment}[args.action](args, run))
        status = 0
    except (ValueError, OSError, KeyError, TypeError, TimeoutError, subprocess.SubprocessError) as error:
        result["error"] = str(error)
        print(f"FAIL: {error}", file=sys.stderr)
    except KeyboardInterrupt:
        result["error"] = "interrupted"
        status = 130
    finally:
        result["totalSeconds"] = time.monotonic() - started
        save(run / "summary.json", result)
    print(json.dumps(result, indent=2), flush=True)
    return status


if __name__ == "__main__":
    sys.exit(main())
