#!/bin/bash
# Checks the built program from outside with an isolated HOME: the MCP
# conversation, automatic indexing, the hook, and registration in Claude Code
# when it is available. Usage: test/e2e.sh "$(cabal list-bin liston-mcp)"
B=$1; H=$(mktemp -d); P=$(mktemp -d); export HOME=$H XDG_DATA_HOME=$H/data CLAUDE_CONFIG_DIR=$H/claude; unset CLAUDE_PROJECT_DIR LISTON_ROOT; fail=0
trap 'rm -rf "$H" "$P"' EXIT
ok(){ if [[ "$2" == *"$3"* ]]; then echo "ok   $1"; else echo "FAIL $1: $2"; fail=1; fi; }
rpc(){ echo "{\"jsonrpc\":\"2.0\",\"id\":$1,\"method\":\"$2\",\"params\":$3}"; }
hook(){ echo "{\"tool_name\":\"$1\",\"cwd\":\"$P\",\"tool_input\":$2}" | "$B" --hook-guard; }
mkdir -p "$P/.git" "$P/sub" "$H/plain"; printf 'def go():\n    pass\n' > "$P/a.py"; for i in $(seq 400); do echo "x = $i"; done >> "$P/a.py"

ok version "$("$B" --version)" "Liston 0."
ok "bad option" "$("$B" --port 1 2>&1)" "Unknown or incomplete arguments"
cd "$P/sub"
out=$( { rpc 1 initialize '{"protocolVersion":"2025-06-18"}'; rpc 2 tools/call '{"name":"search_symbols","arguments":{"query":"go"}}'; } | "$B" 2>"$H/err")
ok initialize "$out" '"serverInfo"'
ok "search from a subdirectory" "$out" "a.py:1-2"
ok "only JSON on stdout" "$(echo "$out" | grep -vc '^{')" 0
ok "quiet on stderr" "x$(cat "$H/err")x" "xx"

rm -rf "$P/.liston"
( rpc 1 ping '{}'; sleep 3 ) | "$B" >/dev/null 2>&1
ok "a repository is indexed at startup" "$(ls "$P/.liston" 2>&1)" graph.sqlite
( cd "$H/plain"; ( rpc 1 ping '{}'; sleep 1 ) | "$B" >/dev/null 2>&1 )
ok "a plain directory is left alone" "x$(ls -A "$H/plain")x" "xx"

ok "hook: large read" "$(hook Read "{\"file_path\":\"$P/a.py\"}")" '"deny"'
ok "hook: own tools" "$(hook mcp__plugin_liston_liston__tests_for '{"symbol":"go"}')" '"allow"'
ok "hook: garbage" "x$(echo nonsense | "$B" --hook-guard)x" "xx"

if command -v claude >/dev/null; then
  ok install "$("$B" install 2>&1)" "Liston is installed"
  ok "install again" "$("$B" install 2>&1)" "Liston is installed"
  # Claude Code only starts servers in a directory that the user trusts.
  python3 - "$P/sub" "$P" <<'PY'
import json, os, sys
path = os.path.join(os.environ["CLAUDE_CONFIG_DIR"], ".claude.json")
data = json.load(open(path)) if os.path.exists(path) else {}
for project in sys.argv[1:]: data.setdefault("projects", {}).setdefault(project, {})["hasTrustDialogAccepted"] = True
json.dump(data, open(path, "w"))
PY
  list=$(claude mcp list 2>&1); ok "Claude Code starts it" "$(echo "$list" | grep -i liston)" "Connected"
  ok "plugin is enabled" "$(claude plugin list 2>&1)" "liston@liston"
  ok uninstall "$("$B" uninstall 2>&1)" "was removed"
  ok "nothing left" "x$(claude plugin list 2>&1 | grep -c 'liston@liston')x" "x0x"
else
  echo "skip registration: claude is not installed"
fi
exit $fail
