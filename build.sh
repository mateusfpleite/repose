#!/bin/bash
set -e

IMAGE_NAME="repose-builder"
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"

echo "==> Building Docker image..."
docker build -f Dockerfile.build -t "$IMAGE_NAME" "$SCRIPT_DIR"

echo "==> Building Repose AppImage..."
docker run --rm \
    -v "$SCRIPT_DIR:/app" \
    -v "$SCRIPT_DIR/src-tauri/target:/app/src-tauri/target" \
    "$IMAGE_NAME"

echo "==> Build complete!"
echo "AppImage location:"
ls -la "$SCRIPT_DIR/src-tauri/target/release/bundle/appimage/" 2>/dev/null || echo "Check src-tauri/target/release/bundle/ for output"
