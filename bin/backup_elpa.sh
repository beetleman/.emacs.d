#!/usr/bin/env bash

set -euo pipefail
umask 077

ROOT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
BACKUP_DIR="$ROOT_DIR/elpa_backup"
HASH_FILE="$BACKUP_DIR/last-backup.sha256"

# Nothing to preserve on a fresh install.
if [[ ! -d "$ROOT_DIR/elpa" ]]; then
  exit 0
fi

# Package directories encode names and versions. Ignore metadata directories.
# This intentionally does not detect same-version edits or VC updates.
PACKAGE_HASH="$(
  for package_dir in "$ROOT_DIR"/elpa/*-[0-9]*; do
    [[ -d "$package_dir" ]] || continue
    printf '%s\n' "${package_dir##*/}"
  done | LC_ALL=C sort | shasum -a 256 | awk '{print $1}'
)"

if [[ -f "$HASH_FILE" && "$(< "$HASH_FILE")" == "$PACKAGE_HASH" ]]; then
  exit 0
fi

mkdir -p -- "$BACKUP_DIR"
TEMP_ARCHIVE="$(mktemp "$BACKUP_DIR/.elpa-backup.XXXXXX")"
trap 'rm -f -- "$TEMP_ARCHIVE"' EXIT
# Reuse the temporary file's unique suffix to avoid same-second collisions.
BACKUP_PATH="$BACKUP_DIR/elpa-$(date +%Y_%m_%d_%H_%M_%S)-${TEMP_ARCHIVE##*.}.tar.gz"

tar -czf "$TEMP_ARCHIVE" -C "$ROOT_DIR" elpa
mv -- "$TEMP_ARCHIVE" "$BACKUP_PATH"
# Record the inventory only after the archive succeeds.
printf '%s\n' "$PACKAGE_HASH" > "$HASH_FILE"
printf '%s\n' "$BACKUP_PATH"
