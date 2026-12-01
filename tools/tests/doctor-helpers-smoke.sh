#!/bin/bash
# Smoke-tests the platform helpers in doctor.sh (port lookup, setup config merge).
# Runs on Linux, macOS and Git Bash on Windows; CI runs it on each.

set -uo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
failures=0

pass() { echo "ok   - $1"; }
fail() { echo "FAIL - $1"; failures=$((failures + 1)); }

# Load only the helper functions; running doctor.sh itself would start its menu.
eval "$(sed -n \
    -e '/^read_local_config_value()/,/^}/p' \
    -e '/^SETUP_OWNED_KEYS=/p' \
    -e '/^restore_unowned_config_keys()/,/^}/p' \
    -e '/^ensure_neo4j_container()/,/^}/p' \
    -e '/^prepare_bind_directories()/,/^}/p' \
    -e '/^conversion_lock_file()/,/^}/p' \
    -e '/^conversion_lock_holder()/,/^}/p' \
    -e '/^release_conversion_lock()/,/^}/p' \
    -e '/^conversion_process_checkout()/,/^}/p' \
    -e '/^guard_concurrent_run()/,/^}/p' \
    -e '/^canonical_file_path()/,/^}/p' \
    -e '/^portal_health_sqlite_path()/,/^}/p' \
    -e '/^portal_serves_database()/,/^}/p' \
    -e '/^pick_free_portal_port()/,/^}/p' \
    -e '/^launch_portal_background()/,/^}/p' \
    "$REPO_ROOT/doctor.sh")"
# shellcheck source=../lib/ports.sh
source "$REPO_ROOT/tools/lib/ports.sh"

for fn in port_listen_pids kill_port_listeners port_in_use \
    read_local_config_value restore_unowned_config_keys; do
    declare -F "$fn" >/dev/null || fail "doctor.sh or tools/lib/ports.sh defines $fn"
done

# Line endings: a CRLF checkout breaks bash before doctor.sh reaches its first command.
if grep -q $'\r' "$REPO_ROOT/doctor.sh"; then
    fail "doctor.sh is checked out with LF line endings"
else
    pass "doctor.sh is checked out with LF line endings"
fi

# A path list reaches .NET split by Path.PathSeparator: ';' and Windows paths on Git Bash.
# shellcheck source=../lib/lma-cli.sh
source "$REPO_ROOT/tools/lib/lma-cli.sh"
list_expected="/c/a b/X.cpy:/c/Y.cpy"
[[ -z "$_LMA_CLI_CYGPATH" ]] || list_expected='C:\a b\X.cpy;C:\Y.cpy'
list_actual="$(lma_cli_native_path_list "/c/a b/X.cpy:/c/Y.cpy")"
if [[ "$list_actual" == "$list_expected" && "$(lma_cli_native_arg "$list_actual")" == "$list_expected" ]]; then
    pass "path lists convert as a whole and pass through untouched afterwards"
else
    fail "path lists convert as a whole and pass through untouched afterwards (got '$list_actual')"
fi

# Port lookup and cleanup work with lsof or, on Git Bash, netstat/taskkill.
port="${DOCTOR_SMOKE_PORT:-58731}"
# Perl ships with Linux, macOS and Git for Windows, so it gives a listener everywhere.
if command -v perl >/dev/null 2>&1; then
    perl -MIO::Socket::INET -e '$s = IO::Socket::INET->new(LocalAddr => "127.0.0.1", LocalPort => $ARGV[0], Listen => 1, ReuseAddr => 1) or die; sleep 60' \
        "$port" >/dev/null 2>&1 &
    server_pid=$!
    for _ in $(seq 1 50); do
        [[ -n "$(port_listen_pids "$port")" ]] && break
        sleep 0.2
    done
    if [[ -n "$(port_listen_pids "$port")" ]]; then
        pass "port_listen_pids sees a listener on $port"
    else
        fail "port_listen_pids sees a listener on $port"
    fi
    kill_port_listeners "$port"
    for _ in $(seq 1 25); do
        [[ -z "$(port_listen_pids "$port")" ]] && break
        sleep 0.2
    done
    if [[ -z "$(port_listen_pids "$port")" ]]; then
        pass "kill_port_listeners frees port $port"
    else
        fail "kill_port_listeners frees port $port"
    fi
    kill "$server_pid" 2>/dev/null || true
    wait "$server_pid" 2>/dev/null || true
fi

if kill_port_listeners "$port"; then
    fail "kill_port_listeners reports nothing to kill on a free port"
else
    pass "kill_port_listeners reports nothing to kill on a free port"
fi

# Re-running setup replaces the AI provider keys but keeps everything else: the Neo4j
# passwords are the only values that open existing graph volumes.
config_dir="$(mktemp -d)"
cat >"$config_dir/previous" <<'EOF'
_CHAT_MODEL="old-model"
COPILOT_GITHUB_TOKEN="old-token"
NEO4J_PASSWORD="volume-password"
NEO4J_CONTAINER="migration-neo4j-second"
COBOL_SOURCE_FOLDER="estates/one"
EOF
cat >"$config_dir/current" <<'EOF'
_CHAT_MODEL="new-model"
NEO4J_PASSWORD="template-default"
COBOL_SOURCE_FOLDER="source"
EOF
restore_unowned_config_keys "$config_dir/previous" "$config_dir/current"
check_value() {
    local key="$1" expected="$2" actual
    actual="$(read_local_config_value "$key" "$config_dir/current")"
    if [[ "$actual" == "$expected" ]]; then
        pass "setup merge: $key is '${expected:-<unset>}'"
    else
        fail "setup merge: $key is '${expected:-<unset>}' (got '$actual')"
    fi
}
check_value _CHAT_MODEL new-model
check_value COPILOT_GITHUB_TOKEN ""
check_value NEO4J_PASSWORD volume-password
check_value NEO4J_CONTAINER migration-neo4j-second
check_value COBOL_SOURCE_FOLDER estates/one
if [[ "$(grep -c '^NEO4J_PASSWORD=' "$config_dir/current")" == 1 ]]; then
    pass "setup merge writes each key once"
else
    fail "setup merge writes each key once"
fi
rm -rf "$config_dir"

mount_dir="$(mktemp -d)"
if (
    REPO_ROOT="$mount_dir"
    NEO4J_PASSWORD="test-only"
    NEO4J_CONTAINER="test-neo4j"
    NEO4J_SERVICE="neo4j"
    RED="" GREEN="" YELLOW="" BLUE="" NC=""
    detect_docker_api_version() { :; }
    ensure_neo4j_image() { :; }
    container_exec() { return 0; }
    docker() { echo false; }
    run_compose() { printf '%s\n' "$*" >>"$mount_dir/compose-calls"; }
    ensure_neo4j_container >"$mount_dir/startup.log" 2>&1 &&
        [[ "$(cat "$mount_dir/compose-calls")" == "up -d neo4j" ]]
); then
    pass "graph startup starts only the Neo4j service"
else
    fail "graph startup starts only the Neo4j service"
fi

if (
    REPO_ROOT="$mount_dir/setup"
    GREEN="" NC=""
    mkdir -p "$REPO_ROOT/Data"
    prepare_bind_directories >"$mount_dir/setup-missing.log" 2>&1 && exit 1
    grep -q "Repository-provided bind directory is missing: $REPO_ROOT/Config" "$mount_dir/setup-missing.log" &&
        [[ ! -e "$REPO_ROOT/Config" ]] || exit 1
    mkdir "$REPO_ROOT/Config"
    prepare_bind_directories >"$mount_dir/setup.log" 2>&1 &&
        [[ -d "$REPO_ROOT/Logs" ]]
); then
    pass "setup creates runtime bind directories but never replaces repository-provided ones"
else
    fail "setup creates runtime bind directories but never replaces repository-provided ones"
fi
rm -rf "$mount_dir"

# Concurrent-run guard: only a conversion in the same checkout blocks one; each git
# worktree has its own output folder.
guard_dir="$(cd "$(mktemp -d)" && pwd -P)"
mkdir -p "$guard_dir/this/bin/Debug/net10.0" "$guard_dir/other/bin/Debug/net10.0"
guard_in() {
    (
        REPO_ROOT="$1"
        RED="" NC=""
        guard_concurrent_run
    ) >"$guard_dir/guard.log" 2>&1
}
# Stands in for a conversion: a process whose command line carries the CLI assembly and
# --source, started in a checkout root as doctor.sh and the portal do.
start_fake_process() {
    printf 'sleep 60;\n' >"$2"
    (cd "$1" && exec perl "$2" --source "$1/source") &
    fake_pid=$!
    for _ in $(seq 1 25); do
        [[ "$(ps -o args= -p "$fake_pid" 2>/dev/null)" == *"$2"* ]] && break
        sleep 0.2
    done
}

if command -v perl >/dev/null 2>&1 && command -v pgrep >/dev/null 2>&1; then
    start_fake_process "$guard_dir/other" "$guard_dir/other/bin/Debug/net10.0/CobolToQuarkusMigration.dll"
    if guard_in "$guard_dir/this"; then
        pass "run guard ignores a conversion in another checkout"
    else
        fail "run guard ignores a conversion in another checkout"
    fi
    if ! guard_in "$guard_dir/other" && grep -q "PID $fake_pid" "$guard_dir/guard.log"; then
        pass "run guard blocks a conversion in the same checkout and names its PID"
    else
        fail "run guard blocks a conversion in the same checkout and names its PID"
    fi
    kill "$fake_pid" 2>/dev/null || true
    wait "$fake_pid" 2>/dev/null || true

    start_fake_process "$guard_dir/this" "$guard_dir/this/doctor.sh"
    mkdir -p "$guard_dir/this/output"
    echo "$fake_pid" >"$guard_dir/this/output/.migration.lock"
    if ! guard_in "$guard_dir/this" && grep -q "doctor.sh PID $fake_pid" "$guard_dir/guard.log"; then
        pass "run guard blocks while a live doctor.sh holds this checkout's lock"
    else
        fail "run guard blocks while a live doctor.sh holds this checkout's lock"
    fi
    kill "$fake_pid" 2>/dev/null || true
    wait "$fake_pid" 2>/dev/null || true
fi

sh -c 'exit 0' &
dead_pid=$!
wait "$dead_pid" 2>/dev/null
mkdir -p "$guard_dir/this/output"
echo "$dead_pid" >"$guard_dir/this/output/.migration.lock"
if guard_in "$guard_dir/this" && [[ ! -e "$guard_dir/this/output/.migration.lock" ]]; then
    pass "run guard ignores a stale lock and releases its own on exit"
else
    fail "run guard ignores a stale lock and releases its own on exit"
fi
rm -rf "$guard_dir"

portal_smoke_dir="$REPO_ROOT/Logs/.portal-smoke-$$"
mkdir -p "$portal_smoke_dir/Data" "$portal_smoke_dir/Logs"
if (
    REPO_ROOT="$portal_smoke_dir"
    RED="" GREEN="" YELLOW="" BLUE="" CYAN="" BOLD="" NC=""
    DEFAULT_MCP_HOST="localhost"
    DEFAULT_MCP_PORT="58740"
    _DOCTOR_INIT_PORT_CHECKED=1
    MCP_WEB_PORT_EXPLICIT=""
    PORTAL_STARTUP_WAIT_SECONDS=0
    open_url_in_browser() { :; }
    DOTNET_CMD="fake_dotnet"
    fake_dotnet() { printf '%s\n' "$MCP_WEB_PORT" >"$portal_smoke_dir/launched-port"; }
    kill_port_listeners() { printf '%s\n' "$1" >"$portal_smoke_dir/killed-port"; }
    port_listen_pids() { [[ "$1" == "58740" ]] && echo 9999 || true; }
    curl() { printf '{"sqlite":{"connected":true,"path":"%s/Data/migration.db"}}' "$portal_smoke_dir"; }

    launch_portal_background "$portal_smoke_dir/Data/migration.db" >"$portal_smoke_dir/reuse.log" 2>&1
    [[ "$PORTAL_REUSED" == "1" && -z "${PORTAL_PID:-}" && ! -e "$portal_smoke_dir/killed-port" && ! -e "$portal_smoke_dir/launched-port" ]] || exit 1

    curl() { printf '{"sqlite":{"connected":true,"path":"%s/other/migration.db"}}' "$portal_smoke_dir"; }
    launch_portal_background "$portal_smoke_dir/Data/migration.db" >"$portal_smoke_dir/fallback.log" 2>&1
    wait "$PORTAL_PID" 2>/dev/null || true
    [[ "$PORTAL_REUSED" == "0" && "$PORTAL_URL" == "http://localhost:58741" && ! -e "$portal_smoke_dir/killed-port" && "$(cat "$portal_smoke_dir/launched-port")" == "58741" ]]
); then
    pass "launch_portal_background reuses matching portal and picks free fallback port without killing existing listener"
else
    fail "launch_portal_background reuses matching portal and picks free fallback port without killing existing listener"
fi
rm -rf "$portal_smoke_dir"

echo ""
if [[ $failures -gt 0 ]]; then
    echo "$failures check(s) failed"
    exit 1
fi
echo "All checks passed"
