#!/bin/bash
#
# Compare engine performance across runtimes: sirocco (engine) vs sirocco (JSC) vs bun vs node
#
# Usage: ./bench/compare_engines.sh [OPTIONS]
#
# Options:
#   -n, --iterations N    Number of runs per benchmark (default: 5)
#   -f, --filter PATTERN  Only run benchmarks matching pattern
#   -b, --benchmarks CSV  Only run the comma-separated benchmark names
#   -h, --help            Show this help
#

set -e

ITERATIONS=5
FILTER=""
BENCHMARKS=""

while [[ $# -gt 0 ]]; do
    case $1 in
        -n|--iterations)
            ITERATIONS="$2"
            shift 2
            ;;
        -f|--filter)
            FILTER="$2"
            shift 2
            ;;
        -b|--benchmarks)
            BENCHMARKS="$2"
            shift 2
            ;;
        -h|--help)
            echo "Usage: ./bench/compare_engines.sh [OPTIONS]"
            echo ""
            echo "Compares: sirocco-engine vs sirocco-jsc vs bun vs node"
            echo ""
            echo "Options:"
            echo "  -n, --iterations N    Number of runs per benchmark (default: 5)"
            echo "  -f, --filter PATTERN  Only run benchmarks matching pattern"
            echo "  -b, --benchmarks CSV  Only run the comma-separated benchmark names"
            echo "  -h, --help            Show this help"
            exit 0
            ;;
        *)
            echo "Unknown option: $1"
            exit 1
            ;;
    esac
done

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
BENCH_DIR="$PROJECT_DIR/bench/engine"

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
PURPLE='\033[0;35m'
CYAN='\033[0;36m'
RESET='\033[0m'
BOLD='\033[1m'
DIM='\033[2m'

SIROCCO="$PROJECT_DIR/_build/default/bin/sirocco.exe"

if [ ! -f "$SIROCCO" ]; then
    echo -e "${RED}Error: Binary not found at $SIROCCO${RESET}"
    echo "Run: make build-prod"
    exit 1
fi

SIROCCO_VERSION=$("$SIROCCO" --version 2>/dev/null || echo "dev")
COMMIT_HASH=$(git -C "$PROJECT_DIR" rev-parse --short HEAD 2>/dev/null || echo "unknown")
REPORTS_DIR="$SCRIPT_DIR/engine/reports"
mkdir -p "$REPORTS_DIR"
REPORT_DATE=$(date +"%Y-%m-%d_%H-%M-%S")
REPORT_FILE="$REPORTS_DIR/${REPORT_DATE}_${COMMIT_HASH}.md"

benchmark_selected() {
    local name="$1"

    if [ -n "$FILTER" ] && [[ ! "$name" == *"$FILTER"* ]]; then
        return 1
    fi

    if [ -z "$BENCHMARKS" ]; then
        return 0
    fi

    local list=",$BENCHMARKS,"
    [[ "$list" == *",$name,"* ]]
}

echo ""
echo -e "${BOLD}============================================================================${RESET}"
echo -e "${BOLD}          Engine Benchmark: sirocco-engine vs sirocco-jsc vs bun vs node${RESET}"
echo -e "${BOLD}============================================================================${RESET}"
echo ""
echo -e "Iterations: ${PURPLE}$ITERATIONS${RESET}  Commit: ${PURPLE}${COMMIT_HASH}${RESET}  Sirocco: ${PURPLE}${SIROCCO_VERSION}${RESET}"
if [ -n "$BENCHMARKS" ]; then
    echo -e "Benchmarks: ${PURPLE}${BENCHMARKS}${RESET}"
fi
echo ""

# Initialize report
cat > "$REPORT_FILE" << EOF
# Engine Benchmark Report

- **Date**: $REPORT_DATE
- **Commit**: $COMMIT_HASH
- **Sirocco**: $SIROCCO_VERSION
- **Bun**: $(bun --version 2>/dev/null || echo "N/A")
- **Node**: $(node --version 2>/dev/null || echo "N/A")
- **Iterations**: $ITERATIONS
- **Benchmarks**: ${BENCHMARKS:-all}

## Results

| Benchmark | Engine (ms) | JSC (ms) | Bun (ms) | Node (ms) | Best |
|-----------|-------------|----------|----------|-----------|------|
EOF

time_cmd() {
    local cmd="$1"
    local total_us=0

    for ((i=1; i<=ITERATIONS; i++)); do
        if [ $i -eq 1 ]; then
            eval "$cmd" > /dev/null 2>&1 || true
        fi
        local start=$EPOCHREALTIME
        eval "$cmd" > /dev/null 2>&1 || true
        local end=$EPOCHREALTIME
        local start_us=${start/./}
        local end_us=${end/./}
        local elapsed_us=$((end_us - start_us))
        total_us=$((total_us + elapsed_us))
    done

    local avg_us=$((total_us / ITERATIONS))
    local ms=$((avg_us / 1000))
    local frac=$(( (avg_us % 1000) / 10 ))
    printf "%d.%02d" "$ms" "$frac"
}

find_best() {
    local engine="$1" jsc="$2" bun_t="$3" node_t="$4"
    local min="$engine" best="Engine"

    if command -v bc &>/dev/null; then
        if [ "$jsc" != "N/A" ] && (( $(echo "$jsc < $min" | bc -l) )); then
            min="$jsc"; best="JSC"
        fi
        if [ "$bun_t" != "N/A" ] && (( $(echo "$bun_t < $min" | bc -l) )); then
            min="$bun_t"; best="Bun"
        fi
        if [ "$node_t" != "N/A" ] && (( $(echo "$node_t < $min" | bc -l) )); then
            min="$node_t"; best="Node"
        fi
    fi
    echo "$best"
}

# Run benchmarks
for script in "$BENCH_DIR"/*.js; do
    [ -f "$script" ] || continue
    name=$(basename "$script" .js)

    if ! benchmark_selected "$name"; then
        continue
    fi

    echo -e "${BOLD}--- $name ---${RESET}"

    # Engine backend
    echo -n "  Engine:  "
    engine_time=$(time_cmd "'$SIROCCO' '$script'")
    echo -e "${CYAN}${engine_time} ms${RESET}"

    # JSC backend
    echo -n "  JSC:     "
    jsc_time=$(time_cmd "'$SIROCCO' --jsc '$script'" 2>/dev/null || echo "N/A")
    echo -e "${BLUE}${jsc_time} ms${RESET}"

    # Bun
    echo -n "  Bun:     "
    if command -v bun &>/dev/null; then
        bun_time=$(time_cmd "bun '$script'")
    else
        bun_time="N/A"
    fi
    echo -e "${PURPLE}${bun_time} ms${RESET}"

    # Node
    echo -n "  Node:    "
    if command -v node &>/dev/null; then
        node_time=$(time_cmd "node '$script'")
    else
        node_time="N/A"
    fi
    echo -e "${YELLOW}${node_time} ms${RESET}"

    best=$(find_best "$engine_time" "$jsc_time" "$bun_time" "$node_time")
    case $best in
        Engine) echo -e "  ${GREEN}Winner: Engine${RESET}" ;;
        *)      echo -e "  ${DIM}Winner: $best${RESET}" ;;
    esac

    # Append to report
    echo "| $name | $engine_time | $jsc_time | $bun_time | $node_time | $best |" >> "$REPORT_FILE"
    echo ""
done

echo -e "${BOLD}============================================================================${RESET}"
echo ""

# Add optimization opportunities section to report
cat >> "$REPORT_FILE" << 'EOF'

## Optimization Opportunities

Based on the results above, focus optimization efforts on benchmarks where:
1. Engine is significantly slower than JSC (indicates bytecode engine overhead)
2. Engine is slower than Bun/Node (indicates fundamental perf gaps)
3. GC pressure benchmarks show high overhead (candidates for NaN-boxing/inline caches)

## How to Use This Report

1. Run `make bench-engine` for detailed per-benchmark statistics with GC data
2. Run `sirocco --profile <bench>.js` for instruction-level profiling
3. Compare against baseline: `make bench-engine-compare`
4. Save new baseline after optimization: `make bench-engine-save-baseline`
EOF

echo -e "${GREEN}Report saved: ${REPORT_FILE}${RESET}"
