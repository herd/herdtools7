#!/usr/bin/env bash
# CI check of a finished archive. The new check directory retains the built site.
set -euo pipefail

if [[ $# != 2 ]]; then
  echo "Usage: $0 ARCHIVE NEW_CHECK_DIRECTORY" >&2
  exit 1
fi

archive=$(realpath "$1")
archive_name=$(basename "$archive")
mkdir "$2"
cp "$archive" "$archive.sha256" "$2/"
cd "$2"
sha256sum -c "$archive_name.sha256"
mkdir extracted
tar -xzf "$archive_name" -C extracted
cd extracted

python3 - <<'PY'
import json
from pathlib import Path

info = json.loads(Path("bundle-info.json").read_text())
if not isinstance(info, dict):
    raise ValueError("bundle-info.json must contain an object")
licence = Path("public/notices/herdtools7/LICENSE.txt")
if not licence.is_file() or licence.stat().st_size == 0:
    raise ValueError(f"Missing or empty packaged notice: {licence}")
for source in Path(".").iterdir():
    if source.is_file() and source.name.upper().startswith(("LICENSE", "LICENCE", "COPYING", "NOTICE")):
        notice = Path("public/notices/frontend") / source.name
        if not notice.is_file():
            raise ValueError(f"Missing packaged frontend notice: {notice}")
PY

npm ci --no-audit --no-fund
npm run build
test -s dist/index.html
