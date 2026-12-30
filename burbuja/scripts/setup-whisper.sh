#!/bin/bash
# Installs faster-whisper in its own venv, so that view_video can transcribe
# videos without subtitles. The model (about 500 MB) downloads on first use.
set -euo pipefail
venv="${BURBUJA_WHISPER_VENV:-$HOME/.local/share/burbuja-mcp/whisper}"
python3 -m venv "$venv"
"$venv/bin/pip" install --only-binary=:all: faster-whisper
