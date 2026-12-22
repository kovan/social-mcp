#!/usr/bin/env bash
# Export the burbuja.info cookies from Epiphany's cookie store into the JSON file
# the MCP server reads (BURBUJA_COOKIES_FILE). Pass the Cloudflare check and log in
# with Epiphany on this machine first: cf_clearance is tied to its User-Agent and IP,
# so forum.clj sends Epiphany's User-Agent. Restart the MCP server afterwards.
set -euo pipefail

DB=${1:-$HOME/.local/share/epiphany/cookies.sqlite}
OUT=${BURBUJA_COOKIES_FILE:-$HOME/burbuja-cookies.json}
TMP=$(mktemp)
trap 'rm -f "$TMP" "$TMP.db"' EXIT

# Copy first: Epiphany may hold the database open.
cp "$DB" "$TMP.db"
python3 - "$TMP.db" > "$TMP" <<'EOF'
import json, sqlite3, sys
rows = sqlite3.connect(sys.argv[1]).execute(
    "select name, value, path, host from moz_cookies where host like '%burbuja.info'")
cookies = [dict(zip(("name", "value", "path", "host"), r)) for r in rows]
names = {c["name"] for c in cookies}
missing = {"cf_clearance", "xf_user"} - names
if missing:
    sys.exit(f"missing cookies: {', '.join(sorted(missing))}")
json.dump(cookies, sys.stdout)
EOF

[[ -f $OUT ]] && cp -p "$OUT" "$OUT.bak"
install -m 600 "$TMP" "$OUT"
echo "wrote $(python3 -c "import json,sys;print(len(json.load(open(sys.argv[1]))))" "$OUT") cookies to $OUT"
