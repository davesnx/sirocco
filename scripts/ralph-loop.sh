#!/usr/bin/env bash
set -euo pipefail

INTERVAL_SECONDS="${RALPH_INTERVAL_SECONDS:-900}"
MAX_ITERATIONS="${RALPH_MAX_ITERATIONS:-0}"
OPENCODE_BIN="${RALPH_OPENCODE_BIN:-opencode}"
OPENCODE_TIMEOUT_SECONDS="${RALPH_OPENCODE_TIMEOUT_SECONDS:-300}"
PRD_DOC="${RALPH_PRD_DOC:-tasks/prd-js-engine-jsc-parity.md}"
TASKK_DOC="${RALPH_TASKK_DOC:-tasks/taskk-js-engine-jsc-parity.md}"
LOG_DIR="${RALPH_LOG_DIR:-tasks/ralph-loop-logs}"
LOOP_VERDICT_PREFIX="Loop verdict:"
LOOP_VERDICT_CONTINUE="continue"
LOOP_VERDICT_STOP_CORRECTNESS="stop-correctness-regression"

if ! [[ "$INTERVAL_SECONDS" =~ ^[0-9]+$ ]] || [ "$INTERVAL_SECONDS" -lt 10 ]; then
  echo "RALPH_INTERVAL_SECONDS must be an integer >= 10"
  exit 1
fi

if ! [[ "$MAX_ITERATIONS" =~ ^[0-9]+$ ]]; then
  echo "RALPH_MAX_ITERATIONS must be an integer >= 0"
  exit 1
fi

if ! [[ "$OPENCODE_TIMEOUT_SECONDS" =~ ^[0-9]+$ ]] || [ "$OPENCODE_TIMEOUT_SECONDS" -lt 30 ]; then
  echo "RALPH_OPENCODE_TIMEOUT_SECONDS must be an integer >= 30"
  exit 1
fi

if ! command -v "$OPENCODE_BIN" >/dev/null 2>&1; then
  echo "Cannot find '$OPENCODE_BIN' in PATH"
  exit 1
fi

if [ ! -f "$PRD_DOC" ]; then
  echo "Missing PRD doc: $PRD_DOC"
  exit 1
fi

if [ ! -f "$TASKK_DOC" ]; then
  echo "Missing task doc: $TASKK_DOC"
  exit 1
fi

mkdir -p "$LOG_DIR"

trim_whitespace() {
  local value="$1"
  value="${value#"${value%%[![:space:]]*}"}"
  value="${value%"${value##*[![:space:]]}"}"
  printf '%s' "$value"
}

extract_loop_verdict() {
  local log_file="$1"
  local line=""
  local verdict=""

  while IFS= read -r line; do
    case "$line" in
      "$LOOP_VERDICT_PREFIX"*)
        verdict="${line#"$LOOP_VERDICT_PREFIX"}"
        ;;
    esac
  done < "$log_file"

  trim_whitespace "$verdict"
}

echo "Starting Ralph loop"
echo "  Interval: ${INTERVAL_SECONDS}s"
echo "  Max iterations: ${MAX_ITERATIONS} (0 = infinite)"
echo "  Per-iteration timeout: ${OPENCODE_TIMEOUT_SECONDS}s"
echo "  PRD: $PRD_DOC"
echo "  Task doc: $TASKK_DOC"
echo "  Logs: $LOG_DIR"

iteration=1
completed_iterations=0
start_epoch="$(date +%s)"
stop_reason=""

while true; do
  now_utc="$(date -u +"%Y-%m-%dT%H:%M:%SZ")"
  stamp="$(date +"%Y-%m-%d_%H-%M-%S")"
  log_file="$LOG_DIR/iteration-${iteration}-${stamp}.log"

  prompt="$(cat <<EOF
You are running in autonomous optimization loop mode.

Primary objective:
- Build a fully functioning JavaScript engine and systematically close the performance gap vs JavaScriptCore.

Source of truth documents:
- $PRD_DOC
- $TASKK_DOC

Execution rules for this iteration:
1) Read both documents.
2) Pick exactly one highest-priority unchecked task from $TASKK_DOC.
3) Implement only that task end-to-end with validation.
4) Run relevant benchmarks/tests, especially the JS engine suite and targeted perf checks.
5) Update $TASKK_DOC by marking completed work and adding follow-up tasks if discovered.
6) Update PRD assumptions/risks only if new findings materially change plan.
7) Output a concise iteration report including metrics and file paths changed.
8) End the report with exactly one machine-readable line: "Loop verdict: continue" unless you hit a correctness regression that could not be fixed/reverted in this iteration, in which case output "Loop verdict: stop-correctness-regression".

Hard constraints:
- Keep changes semantically correct.
- Revert any net-negative perf change.
- Prefer small, measurable, benchmark-backed improvements.
- Never run nested loop orchestration. Do not execute scripts/ralph-loop.sh from inside this loop.
EOF
)"

  echo ""
  echo "--- [$now_utc] Ralph iteration #$iteration ---"

  if timeout "$OPENCODE_TIMEOUT_SECONDS" "$OPENCODE_BIN" run "$prompt" | tee "$log_file"; then
    echo "Iteration #$iteration complete. Log: $log_file"
    completed_iterations=$iteration
  else
    echo "Iteration #$iteration failed. Log: $log_file"
  fi

  loop_verdict="$(extract_loop_verdict "$log_file")"
  case "$loop_verdict" in
    "$LOOP_VERDICT_STOP_CORRECTNESS")
      stop_reason="correctness regression reported by iteration #$iteration"
      echo "Stopping Ralph loop: $stop_reason. Log: $log_file"
      break
      ;;
    "$LOOP_VERDICT_CONTINUE")
      ;;
    "")
      echo "Warning: iteration #$iteration did not emit a loop verdict. Log: $log_file"
      ;;
    *)
      echo "Warning: iteration #$iteration emitted unknown loop verdict '$loop_verdict'. Log: $log_file"
      ;;
  esac

  if [ "$MAX_ITERATIONS" -gt 0 ] && [ "$iteration" -ge "$MAX_ITERATIONS" ]; then
    break
  fi

  iteration=$((iteration + 1))
  echo "Sleeping ${INTERVAL_SECONDS}s..."
  sleep "$INTERVAL_SECONDS"
done

end_epoch="$(date +%s)"
elapsed="$((end_epoch - start_epoch))"
echo "Ralph loop stopped after ${completed_iterations} iteration(s), ${elapsed}s elapsed."

if [ -n "$stop_reason" ]; then
  exit 2
fi
