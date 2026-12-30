#!/bin/bash
#
# Compare Sirocco vs Bun vs Node
#
# Usage: ./bench/compare.sh [OPTIONS]
#
# Options:
#   -n, --iterations N    Number of runs per benchmark (default: 5)
#   -f, --filter PATTERN  Only run benchmarks matching pattern
#   --run-as-cli          Measure full process time (default: true)
#   -h, --help            Show this help
#

set -e

ITERATIONS=5
FILTER=""
RUN_AS_CLI=true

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
        --run-as-cli)
            RUN_AS_CLI="$2"
            shift 2
            ;;
        -h|--help)
            echo "Usage: ./bench/compare.sh [OPTIONS]"
            echo ""
            echo "Options:"
            echo "  -n, --iterations N    Number of runs per benchmark (default: 5)"
            echo "  -f, --filter PATTERN  Only run benchmarks matching pattern"
            echo "  --run-as-cli BOOL     Measure full process time including startup (default: true)"
            echo "                        Set to false to use JS-internal timing via performance.now()"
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
TEST_DIR="$PROJECT_DIR/test"

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
PURPLE='\033[0;35m'
RESET='\033[0m'
BOLD='\033[1m'

check_command() {
    if ! command -v "$1" &> /dev/null; then
        echo -e "${RED}Error: $1 is not installed${RESET}"
        exit 1
    fi
}

check_command bun
check_command node
check_command bc

SIROCCO="$PROJECT_DIR/_build/default/bin/sirocco.exe"

if [ ! -f "$SIROCCO" ]; then
    echo -e "${RED}Error: Binary not found at $SIROCCO${RESET}"
    exit 1
fi

SIROCCO_VERSION=$("$SIROCCO" --version)
COMMIT_HASH=$(git -C "$PROJECT_DIR" rev-parse --short HEAD 2>/dev/null || echo "unknown")
REPORT_DATE=$(date +"%d-%m-%y")
REPORT_TIME=$(date +"%H-%M")
REPORTS_DIR="$SCRIPT_DIR/reports"
mkdir -p "$REPORTS_DIR"
REPORT_FILE="$REPORTS_DIR/${REPORT_DATE}_${REPORT_TIME}_${SIROCCO_VERSION}_${COMMIT_HASH}.txt"

echo ""
echo -e "${BOLD}═══════════════════════════════════════════════════════════════════════════${RESET}"
echo -e "${BOLD}              Sirocco vs Bun vs Node Performance Comparison${RESET}"
echo -e "${BOLD}═══════════════════════════════════════════════════════════════════════════${RESET}"
echo ""
echo -e "Iterations per benchmark: ${PURPLE}$ITERATIONS${RESET}"
if [ "$RUN_AS_CLI" = "true" ]; then
    echo -e "Timing mode: ${PURPLE}CLI (full process time)${RESET}"
else
    echo -e "Timing mode: ${PURPLE}JS (execution only via performance.now())${RESET}"
fi
echo -e "Sirocco: ${PURPLE}${SIROCCO_VERSION}${RESET}"
echo -e "Bun:     ${PURPLE}$(bun --version)${RESET}"
echo -e "Node:    ${PURPLE}$(node --version)${RESET}"
echo ""

declare -a RESULTS

# Measures full process time (startup + execution + teardown)
time_cmd_cli() {
    local cmd="$1"
    local total_us=0

    for ((i=1; i<=ITERATIONS; i++)); do
        # Warmup on first iteration
        if [ $i -eq 1 ]; then
            eval "$cmd" > /dev/null 2>&1 || true
        fi

        # Use bash's EPOCHREALTIME (seconds.microseconds) - no external deps
        local start=$EPOCHREALTIME
        eval "$cmd" > /dev/null 2>&1 || true
        local end=$EPOCHREALTIME
        # Convert to microseconds (remove decimal point)
        local start_us=${start/./}
        local end_us=${end/./}
        local elapsed_us=$((end_us - start_us))
        total_us=$((total_us + elapsed_us))
    done

    # Convert microseconds to milliseconds with 2 decimal places
    local avg_us=$((total_us / ITERATIONS))
    local ms=$((avg_us / 1000))
    local frac=$(( (avg_us % 1000) / 10 ))
    printf "%d.%02d" "$ms" "$frac"
}

# Measures JS execution time only via performance.now()
time_cmd_js() {
    local runtime="$1"
    local script="$2"
    local total_us=0
    local samples=0

    # Create a temp file with the timing wrapper
    local tmpfile=$(mktemp /tmp/bench_XXXXXX.js)
    trap "rm -f $tmpfile" RETURN

    cat > "$tmpfile" << 'WRAPPER_START'
const __benchStart = performance.now();
WRAPPER_START
    cat "$script" >> "$tmpfile"
    cat >> "$tmpfile" << 'WRAPPER_END'
console.log('__BENCH_TIME__:' + (performance.now() - __benchStart));
WRAPPER_END

    for ((i=1; i<=ITERATIONS; i++)); do
        # Warmup on first iteration
        if [ $i -eq 1 ]; then
            $runtime "$tmpfile" > /dev/null 2>&1 || true
        fi

        # Run and extract timing from output
        local output
        output=$($runtime "$tmpfile" 2>/dev/null || true)
        local elapsed
        elapsed=$(echo "$output" | grep '__BENCH_TIME__:' | tail -1 | cut -d: -f2)

        if [ -n "$elapsed" ]; then
            # Convert ms to microseconds for accumulation
            local elapsed_us=$(echo "$elapsed * 1000" | bc | cut -d. -f1)
            total_us=$((total_us + elapsed_us))
            samples=$((samples + 1))
        fi
    done

    # Return N/A if no valid samples (runtime doesn't support performance.now())
    if [ $samples -eq 0 ]; then
        echo "N/A"
        return
    fi

    # Convert microseconds to milliseconds with 2 decimal places
    local avg_us=$((total_us / samples))
    local ms=$((avg_us / 1000))
    local frac=$(( (avg_us % 1000) / 10 ))
    printf "%d.%02d" "$ms" "$frac"
}


find_winner() {
    local sirocco_ms="$1"
    local bun_ms="$2"
    local node_ms="$3"

    # Handle N/A values
    if [ "$sirocco_ms" = "N/A" ] && [ "$bun_ms" = "N/A" ] && [ "$node_ms" = "N/A" ]; then
        echo "none"
        return
    fi

    # Find minimum among valid values
    local min=""
    local winner=""

    if [ "$sirocco_ms" != "N/A" ]; then
        min="$sirocco_ms"
        winner="sirocco"
    fi

    if [ "$bun_ms" != "N/A" ]; then
        if [ -z "$min" ] || (( $(echo "$bun_ms < $min" | bc -l) )); then
            min="$bun_ms"
            winner="bun"
        fi
    fi

    if [ "$node_ms" != "N/A" ]; then
        if [ -z "$min" ] || (( $(echo "$node_ms < $min" | bc -l) )); then
            min="$node_ms"
            winner="node"
        fi
    fi

    echo "$winner"
}

format_comparison() {
    local sirocco_ms="$1"
    local bun_ms="$2"
    local node_ms="$3"

    local winner=$(find_winner "$sirocco_ms" "$bun_ms" "$node_ms")

    case $winner in
        none)
            echo -e "  ${YELLOW}No valid timing data${RESET}"
            ;;
        sirocco)
            local vs_bun="N/A"
            local vs_node="N/A"
            [ "$bun_ms" != "N/A" ] && vs_bun=$(echo "scale=2; $bun_ms / $sirocco_ms" | bc)
            [ "$node_ms" != "N/A" ] && vs_node=$(echo "scale=2; $node_ms / $sirocco_ms" | bc)
            echo -e "  ${GREEN}Sirocco wins${RESET} (${vs_bun}x vs Bun, ${vs_node}x vs Node)"
            ;;
        bun)
            local vs_sirocco="N/A"
            local vs_node="N/A"
            [ "$sirocco_ms" != "N/A" ] && vs_sirocco=$(echo "scale=2; $sirocco_ms / $bun_ms" | bc)
            [ "$node_ms" != "N/A" ] && vs_node=$(echo "scale=2; $node_ms / $bun_ms" | bc)
            echo -e "  ${RED}Bun wins${RESET} (${vs_sirocco}x vs Sirocco, ${vs_node}x vs Node)"
            ;;
        node)
            local vs_sirocco="N/A"
            local vs_bun="N/A"
            [ "$sirocco_ms" != "N/A" ] && vs_sirocco=$(echo "scale=2; $sirocco_ms / $node_ms" | bc)
            [ "$bun_ms" != "N/A" ] && vs_bun=$(echo "scale=2; $bun_ms / $node_ms" | bc)
            echo -e "  ${RED}Node wins${RESET} (${vs_sirocco}x vs Sirocco, ${vs_bun}x vs Bun)"
            ;;
    esac
}

# Run benchmarks
find "$TEST_DIR" -name "*.js" -type f | sort | while read -r script; do
    rel_path="${script#$TEST_DIR/}"
    name="${rel_path%.js}"
    name_display="${rel_path//\//-}"

    if [ -n "$FILTER" ] && [[ ! "$name_display" == *"$FILTER"* ]]; then
        continue
    fi

    echo -e "${BOLD}─────────────────────────────────────────${RESET}"
    echo -e "${BOLD}Benchmark: ${YELLOW}$name_display${RESET}"
    echo -e "${BOLD}─────────────────────────────────────────${RESET}"

    if [ "$RUN_AS_CLI" = "true" ]; then
        # CLI mode: measure full process time
        echo -n "  Sirocco: "
        sirocco_time=$(time_cmd_cli "cd '$PROJECT_DIR' && $SIROCCO 'test/$rel_path'")
        echo -e "${sirocco_time} ms"

        echo -n "  Bun:     "
        bun_time=$(time_cmd_cli "cd '$PROJECT_DIR' && bun 'test/$rel_path'")
        echo -e "${bun_time} ms"

        echo -n "  Node:    "
        node_time=$(time_cmd_cli "cd '$PROJECT_DIR' && node 'test/$rel_path'")
        echo -e "${node_time} ms"
    else
        # JS mode: measure execution time via performance.now()
        echo -n "  Sirocco: "
        sirocco_time=$(time_cmd_js "$SIROCCO" "$script")
        echo -e "${sirocco_time} ms"

        echo -n "  Bun:     "
        bun_time=$(time_cmd_js "bun" "$script")
        echo -e "${bun_time} ms"

        echo -n "  Node:    "
        node_time=$(time_cmd_js "node" "$script")
        echo -e "${node_time} ms"
    fi

    format_comparison "$sirocco_time" "$bun_time" "$node_time"

    RESULTS+=("$name_display|$sirocco_time|$bun_time|$node_time")
    echo ""
done

echo -e "${BOLD}═══════════════════════════════════════════════════════════════════════════${RESET}"
echo -e "${BOLD}                                 Summary${RESET}"
echo -e "${BOLD}═══════════════════════════════════════════════════════════════════════════${RESET}"
echo ""
printf "%-15s %12s %12s %12s %18s\n" "Benchmark" "Sirocco (ms)" "Bun (ms)" "Node (ms)" "Winner"
printf "%-15s %12s %12s %12s %18s\n" "─────────────" "────────────" "────────────" "────────────" "──────────────────"

for result in "${RESULTS[@]}"; do
    IFS='|' read -r name sirocco_ms bun_ms node_ms <<< "$result"

    local_winner=$(find_winner "$sirocco_ms" "$bun_ms" "$node_ms")

    case $local_winner in
        sirocco)
            # Compare to second best
            if (( $(echo "$bun_ms < $node_ms" | bc -l) )); then
                ratio=$(echo "scale=2; $bun_ms / $sirocco_ms" | bc)
            else
                ratio=$(echo "scale=2; $node_ms / $sirocco_ms" | bc)
            fi
            winner_text="Sirocco (${ratio}x)"
            winner="${GREEN}${winner_text}${RESET}"
            ;;
        bun)
            if (( $(echo "$sirocco_ms < $node_ms" | bc -l) )); then
                ratio=$(echo "scale=2; $sirocco_ms / $bun_ms" | bc)
            else
                ratio=$(echo "scale=2; $node_ms / $bun_ms" | bc)
            fi
            winner_text="Bun (${ratio}x)"
            winner="${RED}${winner_text}${RESET}"
            ;;
        node)
            if (( $(echo "$sirocco_ms < $bun_ms" | bc -l) )); then
                ratio=$(echo "scale=2; $sirocco_ms / $node_ms" | bc)
            else
                ratio=$(echo "scale=2; $bun_ms / $node_ms" | bc)
            fi
            winner_text="Node (${ratio}x)"
            winner="${RED}${winner_text}${RESET}"
            ;;
    esac

    winner_len=${#winner_text}
    padding=$((18 - winner_len))
    if [ $padding -lt 0 ]; then padding=0; fi
    printf "%-15s %12s %12s %12s " "$name" "$sirocco_ms" "$bun_ms" "$node_ms"
    printf "%${padding}s" ""
    echo -e "$winner"
done

echo ""
echo -e "${BLUE}Note: Lower times are better. Ratio shows how many times faster than second place.${RESET}"

# Save report to file
{
    echo "Sirocco vs Bun vs Node Performance Comparison"
    echo "=============================================="
    echo ""
    echo "Date: $REPORT_DATE $REPORT_TIME"
    echo "Sirocco: $SIROCCO_VERSION"
    echo "Bun: $(bun --version)"
    echo "Node: $(node --version)"
    echo "Commit: $COMMIT_HASH"
    echo "Iterations: $ITERATIONS"
    echo ""
    printf "%-15s %12s %12s %12s %18s\n" "Benchmark" "Sirocco (ms)" "Bun (ms)" "Node (ms)" "Winner"
    printf "%-15s %12s %12s %12s %18s\n" "─────────────" "────────────" "────────────" "────────────" "──────────────────"

    for result in "${RESULTS[@]}"; do
        IFS='|' read -r name sirocco_ms bun_ms node_ms <<< "$result"
        local_winner=$(find_winner "$sirocco_ms" "$bun_ms" "$node_ms")

        case $local_winner in
            sirocco)
                if (( $(echo "$bun_ms < $node_ms" | bc -l) )); then
                    ratio=$(echo "scale=2; $bun_ms / $sirocco_ms" | bc)
                else
                    ratio=$(echo "scale=2; $node_ms / $sirocco_ms" | bc)
                fi
                winner_text="Sirocco (${ratio}x)"
                ;;
            bun)
                if (( $(echo "$sirocco_ms < $node_ms" | bc -l) )); then
                    ratio=$(echo "scale=2; $sirocco_ms / $bun_ms" | bc)
                else
                    ratio=$(echo "scale=2; $node_ms / $bun_ms" | bc)
                fi
                winner_text="Bun (${ratio}x)"
                ;;
            node)
                if (( $(echo "$sirocco_ms < $bun_ms" | bc -l) )); then
                    ratio=$(echo "scale=2; $sirocco_ms / $node_ms" | bc)
                else
                    ratio=$(echo "scale=2; $bun_ms / $node_ms" | bc)
                fi
                winner_text="Node (${ratio}x)"
                ;;
        esac

        printf "%-15s %12s %12s %12s %18s\n" "$name" "$sirocco_ms" "$bun_ms" "$node_ms" "$winner_text"
    done

    echo ""
    echo "Note: Lower times are better. Ratio shows how many times faster than second place."
} > "$REPORT_FILE"

echo ""
echo -e "${GREEN}Report saved to: ${REPORT_FILE}${RESET}"
