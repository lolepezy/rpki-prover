#!/usr/bin/env bash
set -euo pipefail

USAGE="Usage: deploy.sh <root-directory> [--reset] [--with-validity-api] [--with-rtr] [--with-ccr]"

BASE_ROOT="${1:?$USAGE}"
BASE_ROOT="$(realpath "$BASE_ROOT")"

RESET=0
WITH_VALIDITY_API=0
WITH_RTR=0
WITH_CCR=0
for arg in "${@:2}"; do
    case "$arg" in
        --reset)             RESET=1 ;;
        --with-validity-api) WITH_VALIDITY_API=1 ;;
        --with-rtr)          WITH_RTR=1 ;;
        --with-ccr)          WITH_CCR=1 ;;
        *) echo "Unknown argument: $arg" >&2; echo "$USAGE" >&2; exit 1 ;;
    esac
done

BRANCH="$(git rev-parse --abbrev-ref HEAD)"
BRANCH_SAFE="${BRANCH//\//-}"          # / → - so it's a valid directory name
ROOT="$BASE_ROOT/$BRANCH_SAFE"
mkdir -p "$ROOT"

# Deterministic port in [10000, 59999] derived from the absolute ROOT path.
# Different branches → different ROOT paths → different ports, no manual bookkeeping needed.
PORT=$(( 10000 + $(printf '%s' "$ROOT" | cksum | awk '{print $1}') % 50000 ))

# Same idea for the RTR port, which otherwise defaults to 8283 for every branch
# and would collide. Kept under 32767 because the option is parsed as an Int16.
RTR_PORT=$(( 20000 + $(printf '%s' "$ROOT/rtr" | cksum | awk '{print $1}') % 12000 ))
[ "$RTR_PORT" = "$PORT" ] && RTR_PORT=$(( RTR_PORT + 1 ))

PID_FILE="$ROOT/rpki-prover.pid"

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
(cd "$SCRIPT_DIR" && ./build-local.sh)

cp "$HOME/.cabal/bin/rpki-prover" "$ROOT/rpki-prover.new"

# Kill the previous instance for this branch, if any.
if [ -f "$PID_FILE" ]; then
    OLD_PID="$(cat "$PID_FILE")"
    if kill -0 "$OLD_PID" 2>/dev/null; then
        [ -f "$ROOT/log" ] && mv "$ROOT/log" "$ROOT/log.$(date +%Y%m%d_%H%M%S)"
        kill "$OLD_PID"
        # Wait up to 15 s for a clean shutdown before proceeding.
        for i in $(seq 1 30); do
            kill -0 "$OLD_PID" 2>/dev/null || break
            sleep 0.5
        done
    fi
    rm -f "$PID_FILE"
fi

mv "$ROOT/rpki-prover.new" "$ROOT/rpki-prover"

cd "$ROOT"

EXTRA_FLAGS=()
[ "$RESET" = "1" ]             && EXTRA_FLAGS+=(--reset-cache)
[ "$WITH_VALIDITY_API" = "1" ] && EXTRA_FLAGS+=(--with-validity-api)
[ "$WITH_RTR" = "1" ]          && EXTRA_FLAGS+=(--with-rtr --rtr-port "$RTR_PORT")
[ "$WITH_CCR" = "1" ]          && EXTRA_FLAGS+=(--with-ccr)

./rpki-prover \
    --rpki-root-directory "$ROOT" \
    --cpu-count 8 \
    --log-level debug \
    --http-api-port "$PORT" \
    --allow-overclaiming \
    --show-hidden-config \
    "${EXTRA_FLAGS[@]}" \
    > "$ROOT/log" 2>&1 &

echo $! > "$PID_FILE"

echo "Branch : $BRANCH"
echo "Root   : $ROOT"
echo "Port   : $PORT"
[ "$WITH_RTR" = "1" ] && echo "RTR    : $RTR_PORT"
echo "Flags  : ${EXTRA_FLAGS[*]:-(none)}"
echo "PID    : $(cat "$PID_FILE")"
echo "Log    : $ROOT/log"
