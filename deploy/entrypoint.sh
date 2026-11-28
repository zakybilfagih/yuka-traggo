#!/bin/sh
# The database lives on the Railway volume at $DATA (default /data). An empty
# volume starts with only the default user, as Traggo does.
set -e
DATA="${DATA:-/data}"
mkdir -p "$DATA"
export YUKA_ROOT=/app
export YUKA_SECURE="${YUKA_SECURE:-1}"
export TRAGGO_PORT="${PORT:-${TRAGGO_PORT:-3030}}"
export TRAGGO_DATABASE_CONNECTION="${TRAGGO_DATABASE_CONNECTION:-$DATA/traggo.db}"
exec /app/_build/default/server/main.exe
