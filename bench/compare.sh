#!/bin/bash
#
# Compare Sirocco vs Bun vs Node
#
# Usage: ./bench/compare.sh [OPTIONS]
#
# Options:
#   -n, --iterations N    Number of runs per benchmark (default: 5)
#   -f, --filter PATTERN  Only run benchmarks matching pattern
#   -h, --help            Show this help
#

set -e

ITERATIONS=5
FILTER=""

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
        -h|--help)
            echo "Usage: ./bench/compare.sh [OPTIONS]"
            echo ""
            echo "Options:"
            echo "  -n, --iterations N    Number of runs per benchmark (default: 5)"
            echo "  -f, --filter PATTERN  Only run benchmarks matching pattern"
            echo "  -h, --help            Show this help"
            exit 0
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
echo -e "Sirocco: ${PURPLE}${SIROCCO_VERSION}${RESET}"
echo -e "Bun:     ${PURPLE}$(bun --version)${RESET}"
echo -e "Node:    ${PURPLE}$(node --version)${RESET}"
echo ""

declare -a RESULTS

time_cmd() {
    local cmd="$1"
    local name="$2"
    local total=0

    for ((i=1; i<=ITERATIONS; i++)); do
        # Warmup on first iteration
        if [ $i -eq 1 ]; then
            eval "$cmd" > /dev/null 2>&1 || true
        fi

        # Use nanosecond timestamps from date - no Python overhead
        start=$(date +%s%N)
        eval "$cmd" > /dev/null 2>&1 || true
        end=$(date +%s%N)
        # Convert nanoseconds to milliseconds
        elapsed=$(echo "scale=2; ($end - $start) / 1000000" | bc)
        total=$(echo "$total + $elapsed" | bc)
    done

    avg=$(echo "scale=2; $total / $ITERATIONS" | bc)
    echo "$avg"
}

find_winner() {
    local sirocco_ms="$1"
    local bun_ms="$2"
    local node_ms="$3"

    # Find minimum
    local min="$sirocco_ms"
    local winner="sirocco"

    if (( $(echo "$bun_ms < $min" | bc -l) )); then
        min="$bun_ms"
        winner="bun"
    fi

    if (( $(echo "$node_ms < $min" | bc -l) )); then
        min="$node_ms"
        winner="node"
    fi

    echo "$winner"
}

format_comparison() {
    local sirocco_ms="$1"
    local bun_ms="$2"
    local node_ms="$3"

    local winner=$(find_winner "$sirocco_ms" "$bun_ms" "$node_ms")

    case $winner in
        sirocco)
            local vs_bun=$(echo "scale=2; $bun_ms / $sirocco_ms" | bc)
            local vs_node=$(echo "scale=2; $node_ms / $sirocco_ms" | bc)
            echo -e "  ${GREEN}Sirocco wins${RESET} (${vs_bun}x vs Bun, ${vs_node}x vs Node)"
            ;;
        bun)
            local vs_sirocco=$(echo "scale=2; $sirocco_ms / $bun_ms" | bc)
            local vs_node=$(echo "scale=2; $node_ms / $bun_ms" | bc)
            echo -e "  ${RED}Bun wins${RESET} (${vs_sirocco}x vs Sirocco, ${vs_node}x vs Node)"
            ;;
        node)
            local vs_sirocco=$(echo "scale=2; $sirocco_ms / $node_ms" | bc)
            local vs_bun=$(echo "scale=2; $bun_ms / $node_ms" | bc)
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

    # Run with Sirocco
    echo -n "  Sirocco: "
    sirocco_time=$(time_cmd "cd '$PROJECT_DIR' && $SIROCCO 'test/$rel_path'" "sirocco")
    echo -e "${sirocco_time} ms"

    # Run with Bun
    echo -n "  Bun:     "
    bun_time=$(time_cmd "cd '$PROJECT_DIR' && bun 'test/$rel_path'" "bun")
    echo -e "${bun_time} ms"

    # Run with Node
    echo -n "  Node:    "
    node_time=$(time_cmd "cd '$PROJECT_DIR' && node 'test/$rel_path'" "node")
    echo -e "${node_time} ms"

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
