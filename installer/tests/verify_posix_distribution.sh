#!/usr/bin/env bash
set -euo pipefail
archive=$1
port=${2:-4342}
work=$(mktemp -d /tmp/jsdm-release-qa.XXXXXXXX)
unzip -q "$archive" -d "$work"
cd "$work/JSDMStudio"
bash Install_JSDM_Studio_Linux.sh --check
runtime=$(cat "$HOME/.local/share/JSDMStudio/current-runtime-linux")
export R_LIBS_USER="$runtime/r-library" R_LIBS_SITE=NULL
export RETICULATE_PYTHON="$runtime/python/bin/python"
export JSDM_HMSCHPC_PYTHON="$RETICULATE_PYTHON" PYTHONNOUSERSITE=1
Rscript --vanilla installer/platforms/verify_posix_runtime.R
"$RETICULATE_PYTHON" -I -c 'import sys; sys.path.insert(0, sys.argv[1]); import pyhmsc, tensorflow_probability; print("HMSC_HPC_PYTHON_OK")' "$PWD/external_packages/hmsc-hpc-main"
export JSDM_STUDIO_PREFERENCES_FILE="$work/qa-preferences.json"
read_http() {
  /usr/bin/python3 - "$1" <<'PY'
import sys
from urllib.error import URLError
from urllib.request import urlopen

try:
    with urlopen(sys.argv[1], timeout=5) as response:
        sys.stdout.buffer.write(response.read())
except (URLError, TimeoutError):
    sys.exit(1)
PY
}
bash Launch_in_browser.sh --no-open "$port" > "$work/backend.log" 2>&1 &
server=$!
trap 'kill "$server" 2>/dev/null || true' EXIT
for ((attempt=0; attempt<60; attempt++)); do
  if read_http "http://127.0.0.1:$port/" > "$work/page.html"; then
    grep -q studio-statistical-choices "$work/page.html"
    read_http "http://127.0.0.1:$port/studio-statistical-choices.json" | cmp - www/studio-statistical-choices.json
    read_http "http://127.0.0.1:$port/studio-file-preview-roles.json" | cmp - www/studio-file-preview-roles.json
    read_http "http://127.0.0.1:$port/studio-benchmark-results.json" | cmp - www/studio-benchmark-results.json
    read_http "http://127.0.0.1:$port/studio-benchmark-filters.js" | cmp - www/studio-benchmark-filters.js
    echo "LINUX_ZIP_PREFLIGHT_AND_SHINY_OK: $work"
    if [[ "${3:-}" == --keep-running ]]; then wait "$server"; fi
    exit 0
  fi
  if ! kill -0 "$server" 2>/dev/null; then break; fi
  sleep 1
done
cat "$work/backend.log"
exit 1
