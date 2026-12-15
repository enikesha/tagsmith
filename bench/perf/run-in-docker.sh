#!/usr/bin/env bash
# Reproducible containerized benchmark runner for Tagsmith vs TagLib C++ 2.3.2 vs Mutagen 1.48.1.
#
# Examples:
#   ./bench/perf/run-in-docker.sh
#   ./bench/perf/run-in-docker.sh --local ~/Music --per-format 10
#   ./bench/perf/run-in-docker.sh --tracks 5 --write-trials 3 --no-build
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
IMAGE="${TAGSMITH_PERF_IMAGE:-tagsmith-perf:2.3.2}"
CACHE_VOLUME="${TAGSMITH_PERF_CACHE_VOLUME:-tagsmith-perf-cache}"
BUILD=1
LOCAL_HOST_DIR=""
PASSTHROUGH=()

while [[ $# -gt 0 ]]; do
  case "$1" in
    --no-build)
      BUILD=0
      shift
      ;;
    --image)
      IMAGE="$2"
      shift 2
      ;;
    --local)
      LOCAL_HOST_DIR="$(cd "$2" && pwd)"
      shift 2
      ;;
    *)
      PASSTHROUGH+=("$1")
      shift
      ;;
  esac
done

if [[ "$BUILD" -eq 1 ]]; then
  echo "Building reproducible benchmark image ${IMAGE}..." >&2
  docker build -f "$REPO_ROOT/bench/perf/Dockerfile" -t "$IMAGE" "$REPO_ROOT"
fi

HOST_CPU=""
if [[ "$(uname -s)" == "Darwin" ]]; then
  HOST_CPU="$(sysctl -n machdep.cpu.brand_string 2>/dev/null || true)"
elif [[ -r /proc/cpuinfo ]]; then
  HOST_CPU="$(awk -F': ' '/^model name/{print $2; exit}' /proc/cpuinfo 2>/dev/null || true)"
fi

DOCKER_ARGS=(
  --rm
  -e "HOST_CPU=$HOST_CPU"
  -v "$REPO_ROOT:/repo"
  -v "$CACHE_VOLUME:/cache"
)

if [[ -n "$LOCAL_HOST_DIR" ]]; then
  DOCKER_ARGS+=(-v "$LOCAL_HOST_DIR:/local-music:ro")
  exec docker run "${DOCKER_ARGS[@]}" "$IMAGE" --local /local-music ${PASSTHROUGH[@]+"${PASSTHROUGH[@]}"}
else
  exec docker run "${DOCKER_ARGS[@]}" "$IMAGE" ${PASSTHROUGH[@]+"${PASSTHROUGH[@]}"}
fi
