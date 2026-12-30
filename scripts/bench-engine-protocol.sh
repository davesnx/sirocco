#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"

LOCKED_WARMUP="3"
LOCKED_ITERATIONS="20"
LOCKED_COMPARE_ITERATIONS="5"
LOCKED_TARGET_BENCHMARKS="regexp_match,dispatch,property_access,function_call,closure_capture,array_push,class_creation"

WARMUP="${ENGINE_PROTOCOL_WARMUP:-$LOCKED_WARMUP}"
ITERATIONS="${ENGINE_PROTOCOL_ITERATIONS:-$LOCKED_ITERATIONS}"
COMPARE_ITERATIONS="${ENGINE_PROTOCOL_COMPARE_ITERATIONS:-$LOCKED_COMPARE_ITERATIONS}"
TARGET_BENCHMARKS="${ENGINE_PROTOCOL_TARGET_BENCHMARKS:-$LOCKED_TARGET_BENCHMARKS}"
COMMIT_HASH="$(git -C "$PROJECT_DIR" rev-parse --short HEAD 2>/dev/null || echo unknown)"
ENGINE_REPORTS_DIR="$PROJECT_DIR/bench/engine/reports"

usage() {
  cat <<'EOF'
Usage: scripts/bench-engine-protocol.sh <command> [extra args]

Commands:
  print             Show the locked benchmark protocol
  targeted          Run the targeted engine benchmark set
  targeted-report   Run the targeted set and write JSON/Markdown reports
  full-report       Run the full engine suite and write JSON/Markdown reports
  save-baseline     Save a targeted benchmark baseline under the locked protocol
  compare-baseline  Compare the targeted benchmark baseline under the locked protocol
  compare-targeted  Run cross-runtime compare on the targeted set

Environment overrides:
  ENGINE_PROTOCOL_WARMUP
  ENGINE_PROTOCOL_ITERATIONS
  ENGINE_PROTOCOL_COMPARE_ITERATIONS
  ENGINE_PROTOCOL_TARGET_BENCHMARKS
EOF
}

run_engine_bench() {
  opam exec -- dune exec --root=. ./bench/engine_bench.exe -- "$@"
}

archive_latest_engine_reports() {
  local prefix="$1"
  local latest_json="$2"
  local latest_md="$3"
  local timestamp archive_base archive_json archive_md

  mkdir -p "$ENGINE_REPORTS_DIR"
  timestamp="$(date +"%Y-%m-%d_%H-%M-%S")"
  archive_base="$ENGINE_REPORTS_DIR/${timestamp}_${COMMIT_HASH}_${prefix}"
  archive_json="${archive_base}.json"
  archive_md="${archive_base}.md"

  cp "$latest_json" "$archive_json"
  cp "$latest_md" "$archive_md"

  printf 'Archived %s JSON: %s\n' "$prefix" "$archive_json"
  printf 'Archived %s Markdown: %s\n' "$prefix" "$archive_md"
}

require_locked_target_benchmarks() {
  local command_name="$1"

  if [ "$TARGET_BENCHMARKS" != "$LOCKED_TARGET_BENCHMARKS" ]; then
    printf 'Refusing %s: benchmark set drifted from locked protocol.\n' "$command_name" >&2
    printf '  locked: %s\n' "$LOCKED_TARGET_BENCHMARKS" >&2
    printf '  current: %s\n' "$TARGET_BENCHMARKS" >&2
    exit 1
  fi
}

reject_benchmark_selection_overrides() {
  local command_name="$1"
  shift

  for arg in "$@"; do
    case "$arg" in
      -b|--benchmarks|--benchmarks=*|-f|--filter|--filter=*)
        printf 'Refusing %s: benchmark selection is locked by the protocol wrapper.\n' "$command_name" >&2
        exit 1
        ;;
    esac
  done
}

case "${1:-}" in
  print)
    printf 'warmup=%s\n' "$WARMUP"
    printf 'iterations=%s\n' "$ITERATIONS"
    printf 'compare_iterations=%s\n' "$COMPARE_ITERATIONS"
    printf 'target_benchmarks=%s\n' "$TARGET_BENCHMARKS"
    ;;
  targeted)
    shift
    reject_benchmark_selection_overrides "targeted" "$@"
    run_engine_bench \
      --warmup "$WARMUP" \
      --iterations "$ITERATIONS" \
      --benchmarks "$TARGET_BENCHMARKS" \
      "$@"
    ;;
  targeted-report)
    shift
    reject_benchmark_selection_overrides "targeted-report" "$@"
    run_engine_bench \
      --warmup "$WARMUP" \
      --iterations "$ITERATIONS" \
      --benchmarks "$TARGET_BENCHMARKS" \
      --json-file bench/engine/reports/latest-targeted.json \
      --markdown-file bench/engine/reports/latest-targeted.md \
      --commit "$COMMIT_HASH" \
      "$@"
    ;;
  full-report)
    shift
    run_engine_bench \
      --warmup "$WARMUP" \
      --iterations "$ITERATIONS" \
      --json-file bench/engine/reports/latest.json \
      --markdown-file bench/engine/reports/latest.md \
      --commit "$COMMIT_HASH" \
      "$@"
    archive_latest_engine_reports "full" \
      "$ENGINE_REPORTS_DIR/latest.json" \
      "$ENGINE_REPORTS_DIR/latest.md"
    ;;
  save-baseline)
    shift
    require_locked_target_benchmarks "save-baseline"
    reject_benchmark_selection_overrides "save-baseline" "$@"
    run_engine_bench \
      --warmup "$WARMUP" \
      --iterations "$ITERATIONS" \
      --benchmarks "$TARGET_BENCHMARKS" \
      --save-baseline \
      --commit "$COMMIT_HASH" \
      "$@"
    ;;
  compare-baseline)
    shift
    require_locked_target_benchmarks "compare-baseline"
    reject_benchmark_selection_overrides "compare-baseline" "$@"
    run_engine_bench \
      --warmup "$WARMUP" \
      --iterations "$ITERATIONS" \
      --benchmarks "$TARGET_BENCHMARKS" \
      --compare-baseline \
      --commit "$COMMIT_HASH" \
      "$@"
    ;;
  compare-targeted)
    shift
    require_locked_target_benchmarks "compare-targeted"
    reject_benchmark_selection_overrides "compare-targeted" "$@"
    "$PROJECT_DIR/bench/compare_engines.sh" \
      --iterations "$COMPARE_ITERATIONS" \
      --benchmarks "$TARGET_BENCHMARKS" \
      "$@"
    ;;
  ""|-h|--help)
    usage
    ;;
  *)
    printf 'Unknown command: %s\n\n' "$1" >&2
    usage >&2
    exit 1
    ;;
esac
