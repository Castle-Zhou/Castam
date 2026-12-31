#!/bin/sh
set -eu

usage() {
  echo "usage: $0 <file-or-dir> [--filter <substring>]" >&2
  exit 1
}

if [ "$#" -lt 1 ]; then
  usage
fi

target=$1
shift

filter=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --filter)
      shift
      if [ "$#" -lt 1 ]; then
        usage
      fi
      filter=$1
      shift
      ;;
    *)
      usage
      ;;
  esac
done

if [ ! -e "$target" ]; then
  echo "path not found: $target" >&2
  exit 2
fi

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH= cd -- "$script_dir/../../.." && pwd)
castam_bin="$repo_root/impl/cl/dist/castam"
cir_bin="$repo_root/impl/castam/dist/castam-cir"
run_cl="$repo_root/impl/castam/scripts/run-cl.sh"

tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/castam-test-cl.XXXXXX")
runner_ctm=""
cleanup() {
  if [ -n "$runner_ctm" ] && [ -f "$runner_ctm" ]; then
    rm -f "$runner_ctm"
  fi
  rm -rf "$tmp_dir"
}
trap cleanup EXIT INT TERM HUP

# Resolve target test files, module root, and generate batched Castam test runners
runner_ctm=$(python3 - "$target" "$$" "$tmp_dir" "${CASTAM_TEST_CL_BATCH_SIZE:-3}" <<'PY'
import json
import os
import sys

target = os.path.abspath(sys.argv[1])
pid = sys.argv[2]
tmp_dir = sys.argv[3]
batch_size = max(1, int(sys.argv[4]))

skip_dirs = {"dist", "node_modules", "_build"}

def find_project_root(start_dir):
    cur = start_dir
    while True:
        proj = os.path.join(cur, "project.ctm")
        if os.path.isfile(proj):
            src = os.path.join(cur, "src")
            return src if os.path.isdir(src) else cur
        parent = os.path.dirname(cur)
        if parent == cur:
            return None
        cur = parent

if os.path.isfile(target):
    files = [target]
else:
    files = []
    for root, dirs, names in os.walk(target):
        dirs[:] = sorted(d for d in dirs if not d.startswith(".") and d not in skip_dirs)
        for name in sorted(names):
            if name.endswith(".test.ctm"):
                files.append(os.path.join(root, name))
    files.sort()

if not files:
    sys.stderr.write(f"no *.test.ctm files found: {target}\n")
    sys.exit(1)

mod_root = find_project_root(os.path.dirname(files[0]))
if mod_root is None or not all(os.path.commonpath([mod_root, f]) == mod_root for f in files):
    mod_root = os.path.commonpath([os.path.dirname(f) for f in files])

runner_path = os.path.join(mod_root, f"__test_cl_runner_{pid}.ctm")

def write_batch(batch_idx, batch_files):
    imports = []
    suite_entries = []
    for idx, f in enumerate(batch_files):
        rel = os.path.relpath(f, mod_root).replace(os.sep, "/")
        if not rel.endswith(".ctm"):
            sys.stderr.write(f"unexpected test file extension: {f}\n")
            sys.exit(1)
        mod_name = rel[:-4]
        alias = f"T{idx}"
        imports.append(f"{alias} = import({json.dumps(mod_name, ensure_ascii=False)})")
        suite_entries.append(f"  {alias}.tests")

    runner_src = f"""Strings = import("std:string")
@{{ Test, TestResult }} = import("std:test")
{chr(10).join(imports)}

Counts = {{ passed: Int, failed: Int, skipped: Int }}

RunOut = choice {{
  MkRunOut(counts: Counts, io: affine IO)
}}

joinPath: (String, String) -> String
joinPath = (prefix, name) =>
  if prefix == "" then name else prefix + " > " + name

matchesFilter: (String, String) -> Bool
matchesFilter = (path, filt) =>
  if filt == "" then True else Strings.contains(path, filt)

printFailures: (List(String), affine IO) -> affine IO
printFailures <- (msgs, io) =>
  match (msgs) {{
    @[] => io,
    @[m, ...rest] =>
      let r = os.println("  " + m, io) in
      printFailures(rest, r.io)
  }}

runResult: (String, TestResult, Counts, affine IO) -> RunOut
runResult = (path, res, counts, io) =>
  match (res) {{
    @Pass =>
      let r = os.println("PASS  " + path, io) in
      MkRunOut({{ ...counts, passed = counts.passed + 1 }}, r.io),
    @Fail(msgs) =>
      let r = os.println("FAIL  " + path, io) in
      let io2 = printFailures(msgs, r.io) in
      MkRunOut({{ ...counts, failed = counts.failed + 1 }}, io2)
  }}

mutual {{
  runList: (String, String, List(Test), Counts, affine IO) -> RunOut
  runList <- (prefix, filt, items, counts, io) =>
    match (items) {{
      @[] => MkRunOut(counts, io),
      @[item, ...rest] =>
        let @MkRunOut(c2, io2) = runItem(prefix, filt, item, counts, io) in
        runList(prefix, filt, rest, c2, io2)
    }}

  runItem: (String, String, Test, Counts, affine IO) -> RunOut
  runItem <- (prefix, filt, item, counts, io) =>
    match (item) {{
      @Suite(name, children) =>
        runList(joinPath(prefix, name), filt, children, counts, io),
      @Group(children) =>
        runList(prefix, filt, children, counts, io),
      @Skipped(name) =>
        let path = joinPath(prefix, name) in
        if matchesFilter(path, filt) then
          let r = os.println("SKIP  " + path, io) in
          MkRunOut({{ ...counts, skipped = counts.skipped + 1 }}, r.io)
        else
          MkRunOut(counts, io),
      @PureCase(name, body) =>
        let path = joinPath(prefix, name) in
        if matchesFilter(path, filt) then
          runResult(path, body(), counts, io)
        else
          MkRunOut(counts, io),
      @IOCase(name, body) =>
        let path = joinPath(prefix, name) in
        if matchesFilter(path, filt) then
          let out = body(io) in
          runResult(path, out.result, counts, out.io)
        else
          MkRunOut(counts, io)
    }}
}}

runBatches: (String, List(List(Test)), Counts, affine IO) -> RunOut
runBatches <- (filt, batches, counts, io) =>
  match (batches) {{
    @[] => MkRunOut(counts, io),
    @[batch, ...rest] =>
      let @MkRunOut(c2, io2) = runList("", filt, batch, counts, io) in
      runBatches(filt, rest, c2, io2)
  }}

main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w =>
  let @{{ io, world, args }} = os.start(w) in
  let filt = match (args) {{
    @[f, ..._] => f,
    @[] => ""
  }} in
  let allBatches = [
{("," + chr(10)).join(suite_entries)}
  ] in
  let init = {{ passed = 0, failed = 0, skipped = 0 }} in
  let @MkRunOut(c, io2) = runBatches(filt, allBatches, init, io) in
  let r1 = os.println("", io2) in
  let summary = show(c.passed)
    + " passed, "
    + show(c.failed)
    + " failed, "
    + show(c.skipped)
    + " skipped" in
  let r2 = os.println(summary, r1.io) in
  if c.failed == 0 then
    os.exit(world, r2.io)
  else
    os.exitWithCode(world, 1, r2.io)
"""
    batch_path = os.path.join(tmp_dir, f"batch_{batch_idx:04d}.ctm")
    with open(batch_path, "w", encoding="utf-8") as fh:
        fh.write(runner_src)

for batch_idx, start in enumerate(range(0, len(files), batch_size)):
    write_batch(batch_idx, files[start:start + batch_size])

print(runner_path)
PY
)

sexp_file="$tmp_dir/tests.sexp"
lisp_file="$tmp_dir/tests.lisp"
out_file="$tmp_dir/batch.out"

batch_count=0
for b in "$tmp_dir"/batch_*.ctm; do
  batch_count=$((batch_count + 1))
done

run_one_batch() {
  batch_src=$1
  rm -f "$sexp_file" "$lisp_file"
  cp "$batch_src" "$runner_ctm" &&
  "$castam_bin" export-erased "$runner_ctm" --out "$sexp_file" &&
  if [ -x "$cir_bin" ]; then
    "$cir_bin" emit-cl "$sexp_file" -o "$lisp_file"
  else
    "$castam_bin" run "$repo_root/impl/castam/src/main.ctm" -- emit-cl "$sexp_file" -o "$lisp_file"
  fi &&
  if [ -n "$filter" ]; then
    "$run_cl" "$lisp_file" -- "$filter"
  else
    "$run_cl" "$lisp_file"
  fi
}

if [ "$batch_count" -eq 1 ]; then
  run_one_batch "$tmp_dir/batch_0000.ctm"
  exit 0
fi

total_passed=0
total_failed=0
total_skipped=0
abnormal_fail=0

for batch_src in "$tmp_dir"/batch_*.ctm; do
  set +e
  run_one_batch "$batch_src" >"$out_file"
  status=$?
  set -e

  python3 - "$out_file" "$tmp_dir/parsed.txt" <<'PY'
import re
import sys

with open(sys.argv[1], "r", encoding="utf-8") as fh:
    lines = fh.read().splitlines()

if lines:
    m = re.fullmatch(r"(\d+) passed, (\d+) failed, (\d+) skipped", lines[-1])
else:
    m = None

if m:
    body = lines[:-1]
    if body and body[-1] == "":
        body = body[:-1]
    for line in body:
        print(line)
    summary = f"ok {m.group(1)} {m.group(2)} {m.group(3)}\n"
else:
    for line in lines:
        print(line)
    summary = "err 0 0 0\n"

with open(sys.argv[2], "w", encoding="utf-8") as fh:
    fh.write(summary)
PY

  read -r tag p f s < "$tmp_dir/parsed.txt"
  if [ "$tag" = "ok" ]; then
    total_passed=$((total_passed + p))
    total_failed=$((total_failed + f))
    total_skipped=$((total_skipped + s))
    if [ "$status" -ne 0 ] && [ "$f" -eq 0 ]; then
      abnormal_fail=1
    fi
  else
    abnormal_fail=1
  fi
done

printf '\n%s passed, %s failed, %s skipped\n' "$total_passed" "$total_failed" "$total_skipped"
if [ "$total_failed" -ne 0 ] || [ "$abnormal_fail" -ne 0 ]; then
  exit 1
fi
