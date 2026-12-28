#!/bin/bash
# Development helper script

set -e

cd "$(dirname "$0")/.."

case "$1" in
  build)
    echo "Building dev container..."
    docker-compose build
    ;;
  shell)
    echo "Starting dev shell..."
    xhost +local:docker 2>/dev/null || true
    docker-compose run --rm dev bash
    ;;
  run)
    echo "Running Tauri dev..."
    xhost +local:docker 2>/dev/null || true
    docker-compose run --rm dev bash -c "npm run dev"
    ;;
  elm)
    echo "Building Elm..."
    docker-compose run --rm dev bash -c "npm run elm:build"
    ;;
  *)
    echo "Usage: $0 {build|shell|run|elm}"
    echo ""
    echo "Commands:"
    echo "  build  - Build the dev Docker container"
    echo "  shell  - Open a shell in the container"
    echo "  run    - Run 'npm run dev' (Tauri dev mode)"
    echo "  elm    - Build Elm only"
    exit 1
    ;;
esac
