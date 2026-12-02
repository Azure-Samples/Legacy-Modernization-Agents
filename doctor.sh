#!/bin/bash

# COBOL Migration Tool - All-in-One Management Script
# ===================================================
# This script consolidates all functionality for setup, testing, running, and diagnostics

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
MAGENTA='\033[0;35m'
BOLD='\033[1m'
NC='\033[0m' # No Color
# Variable for the GitHub host, defaults to 'github.com'
GITHUB_HOST="${GITHUB_HOST:-github.com}"
GITHUB_HOST="${GITHUB_HOST#https://}"
GITHUB_HOST="${GITHUB_HOST#http://}"

# Resolve the sqlite3 command, handling Windows (Git Bash / MSYS2) paths
SQLITE3_CMD=""
resolve_sqlite3() {
    if [ -n "$SQLITE3_CMD" ]; then return 0; fi
    if command -v sqlite3 >/dev/null 2>&1; then
        SQLITE3_CMD="sqlite3"
    elif command -v sqlite3.exe >/dev/null 2>&1; then
        SQLITE3_CMD="sqlite3.exe"
    else
        local winget_match
        winget_match=$(find "${LOCALAPPDATA:-/dev/null}/Microsoft/WinGet/Packages" -name "sqlite3.exe" 2>/dev/null | head -1)
        if [ -n "$winget_match" ]; then
            SQLITE3_CMD="$winget_match"
        fi
    fi
    [ -n "$SQLITE3_CMD" ]
}

# Get repository root (directory containing this script). -P resolves symlinks (macOS /tmp is
# /private/tmp) so the paths the parser records match the real paths conversion compares against.
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=tools/lib/ports.sh
source "$REPO_ROOT/tools/lib/ports.sh"
# shellcheck source=tools/lib/lma-cli.sh
source "$REPO_ROOT/tools/lib/lma-cli.sh"
# Helper crashes outlive the terminal; a scan also records its own (see run_native_activity).
export LMA_HELPER_LOG="${LMA_HELPER_LOG:-$REPO_ROOT/Logs/doctor-helpers.log}"

# Read a single key from the local config, without quotes, empty when absent.
# Neo4j fixes each instance's password in its data volume on first start and ignores the
# setting afterwards, so a value that opens an existing volume has to survive re-running setup.
read_local_config_value() {
    local key="$1"
    local file="${2:-$REPO_ROOT/Config/ai-config.local.env}"
    [[ -f "$file" ]] || return 0

    local line
    line=$(grep -E "^${key}=" "$file" 2>/dev/null | tail -1) || true
    [[ -n "$line" ]] || return 0

    local value="${line#"${key}"=}"
    value="${value%\"}"; value="${value#\"}"
    value="${value%\'}"; value="${value#\'}"
    printf '%s' "$value"
}

# Setup owns the AI provider keys and rewrites them; every other key in the previous file
# (Neo4j passwords, container names and ports, folders, tuning) is put back with its old value.
# Those values can be the only ones that open existing data volumes, and losing them silently
# reverted the graph password to the template default.
SETUP_OWNED_KEYS='^(_[A-Z0-9_]*|AZURE_OPENAI_[A-Z0-9_]*|AISETTINGS__[A-Z0-9_]*|COPILOT_[A-Z0-9_]*|GITHUB_HOST)$'

restore_unowned_config_keys() {
    local previous="$1" target="$2"
    [[ -f "$previous" && -f "$target" ]] || return 0

    local merged="$target.merge.$$"
    awk -v owned="$SETUP_OWNED_KEYS" '
        function key_of(line) { return match(line, /^[A-Za-z_][A-Za-z0-9_]*=/) ? substr(line, 1, RLENGTH - 1) : "" }
        FNR == NR {
            k = key_of($0)
            if (k != "" && k !~ owned) { if (!(k in keep)) order[++n] = k; keep[k] = $0 }
            next
        }
        {
            k = key_of($0)
            if (k in keep) { if (!(k in done)) print keep[k]; done[k] = 1; next }
            print
        }
        END {
            header = 0
            for (i = 1; i <= n; i++) {
                if (order[i] in done) continue
                if (!header) { print ""; print "# Kept from the previous configuration"; header = 1 }
                print keep[order[i]]
            }
        }
    ' "$previous" "$target" > "$merged" && mv "$merged" "$target"
}

# Determine the preferred dotnet CLI (favor .NET 10 installations when available)
detect_dotnet_cli() {
    local default_cli="dotnet"
    local cli_candidate="$default_cli"

    # Check if default dotnet has .NET 10 runtime
    if command -v "$default_cli" >/dev/null 2>&1; then
        if "$default_cli" --list-runtimes 2>/dev/null | grep -q "Microsoft.NETCore.App 10."; then
            echo "$default_cli"
            return
        fi
    fi

    # Use whatever dotnet is available
    echo "$cli_candidate"
}

DOTNET_CMD="$(detect_dotnet_cli)"

# The Copilot SDK package downloads its Copilot CLI runtime from GitHub releases on the first
# build. Where a proxy, firewall or VPN blocks the download, every build fails with MSB3923
# before any command runs. An installed Copilot CLI ships a native binary the SDK accepts
# through the CopilotCliBinaryPath build property (MSBuild reads it from the environment), so
# the download is skipped.
copilot_cli_platform() {
    local os arch
    case "$(uname -s)" in
        Darwin) os=darwin ;;
        Linux) os=linux ;;
        MINGW*|MSYS*|CYGWIN*) os=win32 ;;
        *) return 1 ;;
    esac
    case "$(uname -m)" in
        arm64|aarch64) arch=arm64 ;;
        x86_64|amd64) arch=x64 ;;
        *) return 1 ;;
    esac
    echo "$os-$arch"
}

# Follows symlinks without readlink -f, which older macOS lacks.
resolve_symlinks() {
    local path="$1" target
    while [[ -L "$path" ]]; do
        target="$(readlink "$path")"
        [[ "$target" == /* ]] || target="$(dirname "$path")/$target"
        path="$target"
    done
    echo "$(cd "$(dirname "$path")" && pwd -P)/$(basename "$path")"
}

# The native Copilot CLI binary of an installed CLI. npm and Homebrew installs put a Node
# loader script on PATH; the SDK copies the binary into the build output, so it needs the
# native executable the loader starts, not the script.
find_native_copilot_cli() {
    local platform binary="copilot" cli real npm_root candidate
    platform="$(copilot_cli_platform)" || return 1
    [[ "$platform" == win32-* ]] && binary="copilot.exe"

    if cli="$(command -v copilot 2>/dev/null)"; then
        real="$(resolve_symlinks "$cli")"
        if [[ -f "$real" && -x "$real" && "$(head -c 2 "$real" 2>/dev/null)" != "#!" ]]; then
            echo "$real"; return 0
        fi
        candidate="$(dirname "$real")/node_modules/@github/copilot-$platform/$binary"
        [[ -x "$candidate" ]] && { echo "$candidate"; return 0; }
    fi

    if command -v npm >/dev/null 2>&1 && npm_root="$(npm root -g 2>/dev/null)"; then
        for candidate in \
            "$npm_root/@github/copilot/node_modules/@github/copilot-$platform/$binary" \
            "$npm_root/@github/copilot-$platform/$binary"; do
            [[ -x "$candidate" ]] && { echo "$candidate"; return 0; }
        done
    fi
    return 1
}

ensure_copilot_cli_for_build() {
    [[ -n "${CopilotCliBinaryPath:-}" || "${CopilotSkipCliDownload:-}" == "true" ]] && return 0

    local version platform
    version="$(copilot_sdk_cli_version)"
    platform="$(copilot_cli_platform)" || return 0

    # The app project downloads it; the portal gets it through its project reference.
    compgen -G "$REPO_ROOT/obj/*/net*/copilot-cli/${version:-*}/$platform/.copilot-runtime-complete" >/dev/null && return 0

    command -v curl >/dev/null 2>&1 || return 0
    local base="${CopilotCliReleaseBaseUrl:-${COPILOT_CLI_DOWNLOAD_BASE_URL:-https://github.com/github/copilot-cli/releases/download}}"
    local url
    if [[ -n "$version" ]]; then
        url="${base%/}/v$version/github-copilot-$version-$platform.tgz"
        curl -fsSIL -o /dev/null -m 8 "$url" 2>/dev/null && return 0
    else
        # Before the first restore the version is unknown; any answer means the host is reachable.
        url="${base%/}/"
        curl -sSIL -o /dev/null -m 8 "$url" 2>/dev/null && return 0
    fi

    local native
    if native="$(find_native_copilot_cli)"; then
        export CopilotCliBinaryPath="$native"
        echo -e "${YELLOW}ℹ️  The Copilot CLI download is not reachable, so the build uses your installed Copilot CLI:${NC}"
        echo -e "${YELLOW}   $native${NC}"
        return 0
    fi

    echo -e "${YELLOW}⚠️  The first build downloads the Copilot CLI, and this is not reachable:${NC}"
    echo -e "${YELLOW}   $url${NC}"
    echo -e "${YELLOW}   The build will fail with MSB3923 unless one of these is done:${NC}"
    echo -e "${YELLOW}   • allow github.com and release-assets.githubusercontent.com, or set HTTPS_PROXY${NC}"
    echo -e "${YELLOW}   • install the Copilot CLI (npm install -g @github/copilot) and re-run${NC}"
    echo -e "${YELLOW}   • export CopilotCliBinaryPath=<path to a native copilot binary>${NC}"
    echo -e "${YELLOW}   • export COPILOT_CLI_DOWNLOAD_BASE_URL=<your mirror of the copilot-cli releases>${NC}"
    echo -e "${YELLOW}   See docs/building-behind-an-npm-registry-block.md${NC}"
}

copilot_cli_version_of() {
    "$1" --version 2>/dev/null | grep -oE '[0-9]+\.[0-9]+\.[0-9]+' | head -1
}

version_lt() {
    [[ "$1" != "$2" && "$(printf '%s\n%s\n' "$1" "$2" | sort -V | head -1)" == "$1" ]]
}

# The Copilot CLI version the referenced SDK package was built for, read from the restored
# package. Empty before the first restore.
copilot_sdk_cli_version() {
    local package sdk props
    # SDK 2 renamed the package from GitHub.Copilot.SDK to Microsoft.Copilot.SDK.
    for package in Microsoft.Copilot.SDK GitHub.Copilot.SDK; do
        sdk="$(sed -nE "s|.*Include=\"${package//./\\.}\" Version=\"([^\"]+)\".*|\\1|p" "$REPO_ROOT/CobolToQuarkusMigration.csproj" 2>/dev/null | head -1)"
        [[ -n "$sdk" ]] || continue
        props="${NUGET_PACKAGES:-$HOME/.nuget/packages}/$(printf '%s' "$package" | tr '[:upper:]' '[:lower:]')/$sdk/build/$package.props"
        [[ -f "$props" ]] && sed -nE 's|.*<CopilotCliVersion>([^<]+)</CopilotCliVersion>.*|\1|p' "$props" | head -1
        return 0
    done
    return 0
}

# The SDK starts the Copilot CLI it bundles at build time. COPILOT_CLI_PATH (which a Copilot CLI
# session sets in every shell it opens) or CopilotCliBinaryPath swaps in another CLI, and a
# different protocol version fails every AI call with "SDK protocol version mismatch".
check_copilot_cli_versions() {
    local indent="${1:-}" expected installed override
    expected="$(copilot_sdk_cli_version)"

    if command -v copilot >/dev/null 2>&1; then
        installed="$(copilot_cli_version_of copilot)"
    fi
    if [[ -n "$installed" ]]; then
        echo -e "${indent}${BLUE}ℹ️  Copilot CLI version: $installed${expected:+ (this app is built for $expected)}${NC}"
        if [[ -n "$expected" ]] && version_lt "$installed" "$expected"; then
            echo -e "${indent}${YELLOW}⚠️  Your Copilot CLI is older than the version this app is built for. Update it:${NC}"
            echo -e "${indent}${YELLOW}   copilot update   (or: npm install -g @github/copilot@latest)${NC}"
        fi
    fi

    if [[ -n "${COPILOT_CLI_PATH:-}" ]]; then
        override="$(copilot_cli_version_of "$COPILOT_CLI_PATH")"
        if [[ -z "$expected" || "$override" != "$expected" ]]; then
            echo -e "${indent}${YELLOW}⚠️  COPILOT_CLI_PATH is set, so AI calls use Copilot CLI ${override:-of unknown version} instead of the one this app bundles${expected:+ ($expected):}${NC}"
            echo -e "${indent}${YELLOW}   $COPILOT_CLI_PATH${NC}"
            echo -e "${indent}${YELLOW}   A Copilot CLI session sets this in every shell it opens. If AI calls fail with${NC}"
            echo -e "${indent}${YELLOW}   'SDK protocol version mismatch', run from a normal terminal or: unset COPILOT_CLI_PATH${NC}"
        fi
    fi

    if [[ -n "${CopilotCliBinaryPath:-}" && -n "$expected" ]]; then
        override="$(copilot_cli_version_of "$CopilotCliBinaryPath")"
        if [[ -n "$override" ]] && version_lt "$override" "$expected"; then
            echo -e "${indent}${YELLOW}⚠️  The build bundles your installed Copilot CLI $override (CopilotCliBinaryPath), older than${NC}"
            echo -e "${indent}${YELLOW}   the $expected this app is built for. Update it: copilot update${NC}"
        fi
    fi
}
MCP_WEB_PORT_EXPLICIT="${MCP_WEB_PORT:+1}"
_DOCTOR_INIT_PORT_CHECKED=1
DEFAULT_MCP_HOST="localhost"
# MCP_WEB_PORT in Config/ai-config.local.env moves the portal; a shell value still wins at launch.
DEFAULT_MCP_PORT="$(read_local_config_value MCP_WEB_PORT)"
DEFAULT_MCP_PORT="${DEFAULT_MCP_PORT:-5028}"

# Function to show usage
show_usage() {
    echo -e "${BOLD}${BLUE}🧠 COBOL to Java/C# Migration Tool${NC}"
    echo -e "${BLUE}==========================================${NC}"
    echo
    echo -e "${BOLD}Usage:${NC} $0 [command]"
    echo
    echo -e "${BOLD}Available Commands:${NC}"
    echo -e "  ${GREEN}setup${NC}           Interactive configuration setup"
    echo -e "  ${GREEN}test${NC}            Full system validation and testing"
    echo -e "  ${GREEN}run${NC}             Start full migration (auto-detects chunking needs)"
    echo -e "  ${GREEN}convert-only${NC}    Convert COBOL only (skips RE; prompts to reuse persisted RE context)"
    echo -e "  ${GREEN}portal${NC}          Start the web portal (documentation & monitoring)"
    echo -e "  ${GREEN}doctor${NC}          Diagnose configuration issues (default)"
    echo -e "  ${GREEN}reverse-eng${NC}     Run reverse engineering analysis only (no conversion) + Portal"
    echo -e "  ${GREEN}resume${NC}          Resume interrupted migration"
    echo -e "  ${GREEN}monitor${NC}         Monitor migration progress"
    echo -e "  ${GREEN}chunking-health${NC} Check smart chunking infrastructure"
    echo -e "  ${GREEN}validate${NC}        Validate system requirements"
    echo -e "  ${GREEN}conversation${NC}    Generate conversation log from migration data"
    echo -e "  ${GREEN}programs${NC}        List convertible programs with size, parse fidelity and call counts"
    echo -e "  ${GREEN}jcl${NC}             Generate jobs from the JCL alone, without a model, and show what each still needs"
    echo -e "  ${GREEN}estate [C01]${NC}    Cluster the estate into migration waves without a model; with an id, show that slice"
    echo ""
    echo -e "${BOLD}Converting a subset:${NC}"
    echo -e "  ${GREEN}--program NAME${NC}       Convert only this program (repeatable, or comma-separated)"
    echo -e "  ${GREEN}--source DIR${NC}         Use this source directory for conversion or reverse engineering"
    echo -e "  ${GREEN}--job NAME${NC}           Convert the programs this JCL job runs (repeatable, or comma-separated)"
    echo -e "  ${GREEN}--include-callees${NC}    Also convert everything the selection CALLs"
    echo -e "  ${GREEN}--language L${NC}         Java or CSharp (skips the interactive prompt)"
    echo -e "  ${GREEN}--java-framework F${NC}   Spring or Quarkus (selects Java)"
    echo -e "  ${GREEN}--dry-run${NC}            Show what would convert (assisted labels, counts, top reasons), call no model"
    echo -e "  ${GREEN}--reconvert-all${NC}      Convert again programs unchanged since their last conversion"
    echo -e "  ${GREEN}--clean-output${NC}       Clear the target output folder first"
    echo ""
    echo -e "  Copybooks are always included; they are never selected directly."
    echo -e "  A selected name that matches no source file stops the run rather than"
    echo -e "  quietly converting less than you asked for."
    echo ""
    echo -e "  ${CYAN}./doctor.sh programs${NC}"
    echo -e "  ${CYAN}./doctor.sh run --program PAYRB005.cbl --language Java --dry-run${NC}"
    echo -e "  ${CYAN}./doctor.sh convert-only --program PAYRB005.cbl --program PAYRB006.cbl${NC}"
    echo -e "  ${CYAN}./doctor.sh run --program PAYRB005.cbl --include-callees --clean-output${NC}"
    echo ""
    echo -e "${BOLD}JCL:${NC}"
    echo -e "  Jobs are generated from the JCL in every conversion. ${GREEN}--job${NC} converts the programs a job"
    echo -e "  runs, and what they CALL when the portal is up, so the job can run end to end."
    echo ""
    echo -e "  ${CYAN}./doctor.sh jcl --language CSharp${NC}                    jobs only: no model, seconds"
    echo -e "  ${CYAN}./doctor.sh run --job NITEJ001 --language Java --dry-run${NC}"
    echo -e "  ${CYAN}./doctor.sh convert-only --job NITEJ001,NITEJ002${NC}"
    echo
    echo -e "${BOLD}Cobol-REKT (deterministic static analysis):${NC}"
    echo -e "  ${GREEN}rekt-parse${NC}      Parse COBOL into ASTs/flowcharts under output/rekt/"
    echo -e "                  Starforge, the .NET parser, runs in-process: no Docker, no Java"
    echo -e "  ${GREEN}rekt-ingest${NC}     Load parsed artifacts into the REKT Neo4j graph"
    echo -e "  ${GREEN}rekt-full${NC}       Run parse then ingest"
    echo -e "                  ${CYAN}--parallel N${NC} parses N programs at once (1-16, default 1 or REKT_PARSE_JOBS)"
    echo -e "  ${GREEN}rekt-status${NC}     Show Neo4j, graph, and parse output status"
    echo -e "  ${GREEN}teach-parser${NC}    Teach Starforge code it could not read, with your own AI endpoint (asks once per estate before sending)"
    echo -e "                  ${CYAN}run${NC} (default) | ${CYAN}report${NC} | ${CYAN}list${NC} | ${CYAN}remove <id>${NC} | ${CYAN}share <id>${NC}; rules stay in Config/starforge-dialect.local.json"
    echo -e "  ${GREEN}verify-ai-loop${NC}  Check the running portal's AI Loop catalogues native scans:"
    echo -e "                  ${CYAN}--scan <name>${NC} (repeatable, under output/rekt-scans) ${CYAN}[--model-run <id>]${NC}"
    echo
    echo -e "${BOLD}Examples:${NC}"
    echo -e "  $0                   ${CYAN}# Run configuration doctor${NC}"
    echo -e "  $0 setup             ${CYAN}# Interactive setup${NC}"
    echo -e "  $0 test              ${CYAN}# Test configuration and dependencies${NC}"
    echo -e "  $0 reverse-eng       ${CYAN}# Extract business logic only (no conversion) + Portal${NC}"
    echo -e "  $0 run               ${CYAN}# Full migration (auto-chunks large files)${NC}"
    echo -e "  $0 portal            ${CYAN}# Start portal to view docs & reports${NC}"
    echo -e "  $0 convert-only      ${CYAN}# Conversion only (prompts to reuse cached RE results) + UI${NC}"
    echo
    echo -e "${BOLD}Business Logic Persistence (--reuse-re):${NC}"
  echo -e "  RE results are automatically persisted to the database after each run."
  echo -e "  ${GREEN}Mode 1${NC} — Full migration (default): RE runs and writes its report; prompts get no RE context."
  echo -e "  ${GREEN}Mode 2${NC} — ${GREEN}--skip-reverse-engineering${NC}: Pure conversion, no RE context."
  echo -e "  ${GREEN}Mode 3${NC} — ${GREEN}--reuse-re${NC}: Injects RE business logic into conversion prompts: the run's own"
  echo -e "          in a full run, or the latest saved run over the same source with --skip-reverse-engineering."
  echo -e "          Off by default: on Bank-of-Z it made converters follow the summary and drop COBOL paths."
  echo -e "  The ${GREEN}convert-only${NC} command prompts interactively for the --reuse-re choice."
  echo -e "  To view or delete persisted RE results, open the Portal → 🔬 RE Results button."
  echo
  echo -e "${BOLD}Smart Chunking (v0.2):${NC}"
    echo -e "  Large files (>150K chars or >3000 lines) are automatically"
    echo -e "  routed through SmartMigrationOrchestrator for optimal processing."
    echo -e "  - Full Migration: Uses ChunkedMigrationProcess for conversion"
    echo -e "  - RE-Only Mode: Uses ChunkedReverseEngineeringProcess for analysis"
    echo -e "  No manual chunking flags required - detection is automatic."
    echo
  echo -e "${BOLD}Conversion Parity (preview):${NC}"
  echo -e "  After conversion, generated code is checked for structural coverage of the"
  echo -e "  COBOL it came from. Results go to output/<target>/conversion-parity.json"
  echo -e "  and the migration report. Parity never alters generated output."
  echo -e "  ${GREEN}MIN_PROGRAM_SCORE${NC}=0.75   Flag programs scoring below this (0 still flags lost axes)"
  echo -e "  ${GREEN}ON_LOW_SCORE${NC}=warn       'stop' also sets exit code 4"
  echo -e "  $0 run               ${CYAN}# default: flag below 0.75, warn only${NC}"
  echo -e "  MIN_PROGRAM_SCORE=0.8 ON_LOW_SCORE=stop $0 run   ${CYAN}# fail CI on a low score${NC}"
  echo
}

# Resolve the migration database path (absolute) from config or environment
get_migration_db_path() {
    ensure_lma_cli || return 1
    lma_cli doctor-report db-path --repo-root "$REPO_ROOT"
}

# Fetch the latest migration run summary from SQLite (if available)
get_latest_run_summary() {
    local db_path="$1"
    [[ -n "$db_path" && -f "$db_path" ]] || return 1
    ensure_lma_cli || return 1
    lma_cli doctor-report latest-run "$db_path"
}

open_url_in_browser() {
    local url="$1"
    local auto_open="${MCP_AUTO_OPEN:-1}"
    if [[ "$auto_open" != "1" ]]; then
        return
    fi

    case "$(uname -s)" in
        Darwin)
            if command -v open >/dev/null 2>&1; then
                open "$url" >/dev/null 2>&1 &
            fi
            ;;
        Linux)
            if command -v xdg-open >/dev/null 2>&1; then
                xdg-open "$url" >/dev/null 2>&1 &
            fi
            ;;
        CYGWIN*|MINGW*|MSYS*|Windows_NT)
            if command -v powershell.exe >/dev/null 2>&1; then
                powershell.exe -NoProfile -Command "Start-Process '$url'" >/dev/null 2>&1 &
            elif command -v cmd.exe >/dev/null 2>&1; then
                cmd.exe //c start "" "$url"
            fi
            ;;
    esac
}

launch_mcp_web_ui() {
    local db_path="$1"
    local host="${MCP_WEB_HOST:-$DEFAULT_MCP_HOST}"
    local port="${MCP_WEB_PORT:-$DEFAULT_MCP_PORT}"
    local url="http://$host:$port"

    # Ensure AI env is loaded (chat vs responses) before launching portal/MCP
    if ! load_configuration || ! load_ai_config; then
        echo -e "${RED}❌ Failed to load AI configuration. Portal launch aborted.${NC}"
        return 1
    fi

    echo ""
    echo -e "${BLUE}🌐 Launching MCP Web UI...${NC}"
    echo "================================"
    echo -e "Using database: ${BOLD}$db_path${NC}"

    if summary=$(get_latest_run_summary "$db_path" 2>/dev/null); then
        IFS='|' read -r run_id status completed_at <<<"$summary"
        echo -e "Latest migration run: ${GREEN}#${run_id}${NC} (${status})"
        if [[ -n "$completed_at" ]]; then
            echo -e "Completed at: $completed_at"
        fi
        echo ""
    fi

    echo -e "${BLUE}➡️  Starting web server at${NC} ${BOLD}$url${NC}"
    
    # Check if port is already in use and clean up (only kill the LISTEN socket owner)
    if [[ -n "$(port_listen_pids "$port")" ]]; then
        echo -e "${YELLOW}⚠️  Port $port is already in use. Cleaning up...${NC}"
        kill_port_listeners "$port" && echo -e "${GREEN}✅ Killed existing process on port $port${NC}" || true
        sleep 1
    fi
    
    echo -e "${BLUE}➡️  Press Ctrl+C to stop the UI and exit.${NC}"

    open_url_in_browser "$url"

    export MIGRATION_DB_PATH="$db_path"
    ASPNETCORE_URLS="$url" ASPNETCORE_HTTP_PORTS="$port" "$DOTNET_CMD" run --project "$REPO_ROOT/McpChatWeb"
}

canonical_file_path() {
    local target="${1:-}"
    [[ -n "$target" ]] || return 1
    if [[ -L "$target" ]] && declare -F resolve_symlinks >/dev/null 2>&1; then
        target="$(resolve_symlinks "$target")"
    fi
    local dir base resolved_dir
    dir="$(dirname "$target")"
    base="$(basename "$target")"
    if [[ -d "$dir" ]]; then
        resolved_dir="$(cd "$dir" 2>/dev/null && pwd -P)" || resolved_dir="$dir"
    else
        resolved_dir="$dir"
    fi
    printf '%s/%s\n' "${resolved_dir%/}" "$base"
}

portal_health_sqlite_path() {
    local base_url="${1%/}"
    command -v curl >/dev/null 2>&1 || return 1
    local payload
    payload="$(curl -fsS --max-time 2 "$base_url/api/health/databases" 2>/dev/null)" || return 1
    [[ -n "$payload" ]] || return 1
    if command -v perl >/dev/null 2>&1; then
        printf '%s' "$payload" | perl -MJSON::PP -e '
            my $raw = do { local $/; <STDIN> };
            my $doc = eval { decode_json($raw) };
            if ($doc && ref($doc) eq "HASH" && ref($doc->{sqlite}) eq "HASH" && defined $doc->{sqlite}{path}) {
                print $doc->{sqlite}{path};
            }
        ' 2>/dev/null
    else
        printf '%s' "$payload" | sed -n 's/.*"sqlite"[^{]*{[^}]*"path"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/\1/p' | head -n 1
    fi
}

portal_serves_database() {
    local base_url="$1" expected_db="$2" reported_db canon_reported canon_expected
    reported_db="$(portal_health_sqlite_path "$base_url")" || return 1
    [[ -n "$reported_db" ]] || return 1
    canon_reported="$(canonical_file_path "$reported_db")" || return 1
    canon_expected="$(canonical_file_path "$expected_db")" || return 1
    [[ "$canon_reported" == "$canon_expected" ]]
}

pick_free_portal_port() {
    local start_port="$1" end_port="${2:-$((start_port + 10))}" candidate
    for ((candidate = start_port; candidate <= end_port; candidate++)); do
        if [[ -z "$(port_listen_pids "$candidate")" ]]; then
            printf '%s\n' "$candidate"
            return 0
        fi
    done
    return 1
}

# Function to launch portal in background for monitoring during migration
launch_portal_background() {
    local db_path="${1:-$REPO_ROOT/Data/migration.db}"
    local host="${MCP_WEB_HOST:-${DEFAULT_MCP_HOST:-localhost}}"
    local port="${MCP_WEB_PORT:-${DEFAULT_MCP_PORT:-5028}}"
    local url="http://$host:$port"
    local port_forced=0
    if [[ "${MCP_WEB_PORT_EXPLICIT:-0}" == "1" || "${FORCE_PORTAL_RESTART:-0}" == "1" ]]; then
        port_forced=1
    elif [[ -z "${_DOCTOR_INIT_PORT_CHECKED:-}" && -n "${MCP_WEB_PORT:-}" ]]; then
        port_forced=1
    fi
    PORTAL_PID=""
    PORTAL_REUSED=0
    PORTAL_URL="$url"

    echo ""
    echo -e "${BLUE}🌐 Launching Portal in Background for Monitoring...${NC}"
    echo "===================================================="

    if [[ -n "$(port_listen_pids "$port")" ]]; then
        if [[ "${FORCE_PORTAL_RESTART:-0}" != "1" ]] && portal_serves_database "$url" "$db_path"; then
            echo -e "${GREEN}♻️  Reusing existing portal at ${BOLD}$url${NC} (SQLite: $db_path)"
            PORTAL_REUSED=1
            echo -e "${CYAN}📊 Monitor migration progress in portal: $url${NC}"
            echo -e "${CYAN}📄 Click 'Migration Monitor' button to see real-time progress${NC}"
            echo ""
            return 0
        fi
        if [[ "$port_forced" == "1" ]]; then
            echo -e "${YELLOW}⚠️  Port $port was explicitly requested and is in use. Replacing existing listener...${NC}"
            kill_port_listeners "$port" && echo -e "${GREEN}✅ Killed existing process on port $port${NC}" || true
            sleep 1
        else
            local fallback_port
            if fallback_port="$(pick_free_portal_port "$((port + 1))" "$((port + 11))")"; then
                echo -e "${YELLOW}⚠️  Port $port is already in use by another process; using free port $fallback_port instead.${NC}"
                port="$fallback_port"
                url="http://$host:$port"
                PORTAL_URL="$url"
            else
                echo -e "${YELLOW}⚠️  Port $port and fallback ports $((port + 1))-$((port + 11)) are all in use; leaving existing listeners untouched (set MCP_WEB_PORT to force a port).${NC}"
                PORTAL_URL=""
                return 0
            fi
        fi
    fi

    mkdir -p "$REPO_ROOT/Logs"
    export MIGRATION_DB_PATH="$db_path"
    MCP_WEB_PORT="$port" ASPNETCORE_URLS="$url" ASPNETCORE_HTTP_PORTS="$port" "$DOTNET_CMD" run --project "$REPO_ROOT/McpChatWeb" > "$REPO_ROOT/Logs/portal.log" 2>&1 &
    PORTAL_PID=$!

    # Wait for portal to start
    echo -e "${BLUE}⏳ Waiting for portal to start...${NC}"
    local max_wait="${PORTAL_STARTUP_WAIT_SECONDS:-15}"
    local waited=0
    while [[ -z "$(port_listen_pids "$port")" ]]; do
        sleep 1
        waited=$((waited + 1))
        if [[ $waited -ge $max_wait ]]; then
            echo -e "${YELLOW}⚠️  Portal may not have started yet, continuing...${NC}"
            break
        fi
    done

    if [[ -n "$(port_listen_pids "$port")" ]]; then
        echo -e "${GREEN}✅ Portal running at ${BOLD}$url${NC} (PID: $PORTAL_PID)"
        open_url_in_browser "$url"
    fi

    echo -e "${CYAN}📊 Monitor migration progress in portal: $url${NC}"
    echo -e "${CYAN}📄 Click 'Migration Monitor' button to see real-time progress${NC}"
    echo ""
}

# Function to stop background portal
stop_portal_background() {
    if [[ -n "$PORTAL_PID" ]] && kill -0 "$PORTAL_PID" 2>/dev/null; then
        echo -e "${BLUE}🛑 Stopping background portal (PID: $PORTAL_PID)...${NC}"
        kill "$PORTAL_PID" 2>/dev/null
        wait "$PORTAL_PID" 2>/dev/null
        echo -e "${GREEN}✅ Portal stopped${NC}"
    fi
}

# Function to run portal standalone
run_portal() {
    echo -e "${BLUE}🌐 Starting Migration Portal${NC}"
    echo "============================="
    echo ""
    echo "The portal provides:"
    echo "  • 📊 Migration monitoring and progress"
    echo "  • 📄 Architecture documentation with Mermaid diagrams"
    echo "  • 📋 Reverse engineering reports with business logic"
    echo "  • 🔄 Real-time agent chat and chunk status"
    echo ""
    
    local db_path
    if ! db_path="$(get_migration_db_path)" || [[ -z "$db_path" ]]; then
        db_path="$REPO_ROOT/Data/migration.db"
        echo -e "${YELLOW}ℹ️  Using default database path: $db_path${NC}"
    fi
    
    # Check for generated RE report
    if [[ -f "$REPO_ROOT/output/reverse-engineering-details.md" ]]; then
        echo -e "${GREEN}✅ Reverse engineering report available in portal${NC}"
    else
        echo -e "${YELLOW}ℹ️  No RE report yet - run './doctor.sh reverse-eng' first${NC}"
    fi
    echo ""
    
    launch_mcp_web_ui "$db_path"
}

# Function to load configuration
load_configuration() {
    if [[ -f "$REPO_ROOT/Config/load-config.sh" ]]; then
        source "$REPO_ROOT/Config/load-config.sh"
        local config_status=$?
        if [[ $config_status -ne 0 ]]; then
            return $config_status
        fi

        if [[ -z "${NEO4J_PASSWORD:-}" && -f "$REPO_ROOT/Config/ai-config.local.env" ]]; then
            local neo4j_line
            neo4j_line=$(grep -E '^NEO4J_PASSWORD=' "$REPO_ROOT/Config/ai-config.local.env" | tail -1)
            if [[ -n "$neo4j_line" ]]; then
                export NEO4J_PASSWORD="${neo4j_line#NEO4J_PASSWORD=}"
                NEO4J_PASSWORD="${NEO4J_PASSWORD%\"}"
                NEO4J_PASSWORD="${NEO4J_PASSWORD#\"}"
                NEO4J_PASSWORD="${NEO4J_PASSWORD%\'}"
                NEO4J_PASSWORD="${NEO4J_PASSWORD#\'}"
                export NEO4J_PASSWORD
            fi
        fi

        if [[ -n "${NEO4J_PASSWORD:-}" ]]; then
            export ApplicationSettings__Neo4j__Password="$NEO4J_PASSWORD"
        fi
        return 0
    else
        echo -e "${RED}❌ Configuration loader not found: Config/load-config.sh${NC}"
        return 1
    fi
}

# Verify that configured model deployments exist on the Azure OpenAI resource
check_model_deployments() {
    echo ""
    echo -e "${BLUE}🤖 Verifying Model Deployments${NC}"
    echo "================================="

    local endpoint="${AZURE_OPENAI_ENDPOINT}"
    local api_key="${AZURE_OPENAI_API_KEY}"
    local has_api_key=false
    local token=""

    # Determine auth method
    if [[ -n "$api_key" ]] && [[ "$api_key" != *"your-"* ]] && [[ "$api_key" != *"placeholder"* ]] && [[ "$api_key" != *"key-placeholder"* ]]; then
        has_api_key=true
    fi

    if [[ "$has_api_key" == false ]]; then
        if command -v az >/dev/null 2>&1 && az account show >/dev/null 2>&1; then
            token=$(az account get-access-token --resource "https://cognitiveservices.azure.com" --query "accessToken" -o tsv 2>/dev/null)
            if [[ -z "$token" ]]; then
                echo -e "  ${YELLOW}⚠️  Could not obtain Azure AD token, skipping deployment check${NC}"
                return 0
            fi
        else
            echo -e "  ${YELLOW}⚠️  No auth available, skipping deployment check${NC}"
            return 0
        fi
    fi

    # Collect unique deployment names and their roles
    local code_deploy="${AISETTINGS__DEPLOYMENTNAME}"
    local chat_deploy="${AISETTINGS__CHATDEPLOYMENTNAME}"

    # Build parallel arrays (bash 3 compatible, no associative arrays)
    local deploy_names=""
    local deploy_roles=""

    if [[ -n "$code_deploy" ]]; then
        deploy_names="$code_deploy"
        deploy_roles="code model (migration agents)"
    fi
    if [[ -n "$chat_deploy" ]] && [[ "$chat_deploy" != "$code_deploy" ]]; then
        deploy_names="${deploy_names}|${chat_deploy}"
        deploy_roles="${deploy_roles}|chat model (portal & reports)"
    elif [[ -n "$chat_deploy" ]] && [[ -n "$deploy_roles" ]]; then
        deploy_roles="${deploy_roles} + chat model"
    fi

    if [[ -z "$deploy_names" ]]; then
        echo -e "  ${YELLOW}⚠️  No deployment names configured, skipping check${NC}"
        return 0
    fi

    local all_ok=true
    local api_version="2024-06-01"
    local idx=0

    IFS='|' read -ra _deploy_arr <<< "$deploy_names"
    IFS='|' read -ra _role_arr <<< "$deploy_roles"

    for deploy_name in "${_deploy_arr[@]}"; do
        local role="${_role_arr[$idx]}"
        idx=$((idx + 1))

        # Use a lightweight inference probe: POST a minimal (invalid) chat completion.
        # This only needs inference-level RBAC permissions.
        # Expected: 400 = deployment exists, 404 = not found, 200 = also exists.
        local test_url="${endpoint%/}/openai/deployments/${deploy_name}/chat/completions?api-version=${api_version}"
        local tmp_resp
        tmp_resp=$(mktemp)
        local curl_args=("-s" "-o" "$tmp_resp" "-w" "%{http_code}" "--connect-timeout" "10" "--max-time" "15")
        local http_status=""
        local post_body='{"messages":[],"max_tokens":1}'

        if [[ "$has_api_key" == true ]]; then
            http_status=$(curl "${curl_args[@]}" -X POST -H "api-key: $api_key" -H "Content-Type: application/json" -d "$post_body" "$test_url" 2>/dev/null)
        else
            http_status=$(curl "${curl_args[@]}" -X POST -H "Authorization: Bearer $token" -H "Content-Type: application/json" -d "$post_body" "$test_url" 2>/dev/null)
        fi

        local body
        body=$(cat "$tmp_resp" 2>/dev/null)
        rm -f "$tmp_resp"

        # 400 = deployment exists but our dummy request is invalid (expected)
        # 200 = deployment exists and responded
        # 404 = deployment truly not found
        if [[ "$http_status" == "200" ]] || [[ "$http_status" == "400" ]]; then
            echo -e "  ${GREEN}✅ Deployment '${deploy_name}' exists${NC} (${role})"
        elif [[ "$http_status" == "404" ]]; then
            # Check error code to distinguish "deployment not found" from "endpoint not found"
            local error_code=""
            if command -v jq >/dev/null 2>&1; then
                error_code=$(echo "$body" | jq -r '(.error.code // empty)' 2>/dev/null)
            fi
            if [[ "$error_code" == "DeploymentNotFound" ]]; then
                echo -e "  ${RED}❌ Deployment '${deploy_name}' NOT FOUND${NC} (${role})"
                echo -e "     ${YELLOW}Create this deployment in the Azure portal or update the name in Config/ai-config.local.env${NC}"
                all_ok=false
            else
                echo -e "  ${RED}❌ Deployment '${deploy_name}' NOT FOUND (HTTP 404)${NC} (${role})"
                echo -e "     ${YELLOW}Create this deployment in the Azure portal or update the name in Config/ai-config.local.env${NC}"
                all_ok=false
            fi
        elif [[ "$http_status" == "429" ]]; then
            echo -e "  ${GREEN}✅ Deployment '${deploy_name}' exists${NC} (${role}) ${YELLOW}(rate limited)${NC}"
        else
            local error_msg=""
            if command -v jq >/dev/null 2>&1; then
                error_msg=$(echo "$body" | jq -r '(.error.message // .error.code // empty)' 2>/dev/null)
            fi
            echo -e "  ${YELLOW}⚠️  Deployment '${deploy_name}' check returned HTTP ${http_status}${NC} (${role})"
            if [[ -n "$error_msg" ]]; then
                echo -e "     ${YELLOW}Error: $error_msg${NC}"
            fi
        fi
    done

    echo ""
    if [[ "$all_ok" == false ]]; then
        echo -e "  ${RED}❌ One or more model deployments are missing.${NC}"
        echo -e "  ${YELLOW}Fix: Verify deployment names in Config/ai-config.local.env match your Azure OpenAI resource.${NC}"
        return 1
    fi

    return 0
}

# Pre-check: verify AI connectivity via API key or Azure AD (Entra ID) auth
check_ai_connectivity() {
    echo ""
    echo -e "${BLUE}🔌 Pre-Check: AI Service Connectivity${NC}"
    echo "======================================="

    # GitHub Copilot SDK uses the Copilot CLI, not Azure endpoints
    if [[ "${AZURE_OPENAI_SERVICE_TYPE}" == "GitHubCopilot" ]]; then
        echo -e "  Provider: ${GREEN}GitHub Copilot SDK${NC}"
        if command -v copilot >/dev/null 2>&1; then
            echo -e "  Copilot CLI: ${GREEN}✅ found${NC}"
        else
            echo -e "  Copilot CLI: ${RED}❌ not found in PATH${NC}"
            return 1
        fi
        echo -e "  Model: ${GREEN}${AISETTINGS__MODELID:-not set}${NC}"
        echo ""
        return 0
    fi

    local endpoint="${AZURE_OPENAI_ENDPOINT}"
    local api_key="${AZURE_OPENAI_API_KEY}"
    local deployment="${AZURE_OPENAI_DEPLOYMENT_NAME}"

    # Determine authentication method
    local auth_method=""
    local has_api_key=false
    local has_azure_ad=false

    # Check for valid API key
    if [[ -n "$api_key" ]] && [[ "$api_key" != *"your-"* ]] && [[ "$api_key" != *"placeholder"* ]] && [[ "$api_key" != *"key-placeholder"* ]]; then
        has_api_key=true
        auth_method="API Key"
    fi

    # Check for Azure AD / Entra ID login
    if command -v az >/dev/null 2>&1; then
        if az account show >/dev/null 2>&1; then
            has_azure_ad=true
            local az_account
            az_account=$(az account show --query "{name:name, user:user.name}" -o tsv 2>/dev/null)
            if [[ "$has_api_key" == true ]]; then
                auth_method="API Key (Azure AD also available)"
            else
                auth_method="Azure AD (Entra ID)"
            fi
        fi
    fi

    # Fail if neither auth method is available
    if [[ "$has_api_key" == false ]] && [[ "$has_azure_ad" == false ]]; then
        echo -e "${RED}❌ No valid authentication found!${NC}"
        echo ""
        echo "  You must configure one of the following:"
        echo "    1) Set a valid API key in Config/ai-config.local.env"
        echo "    2) Log in via Azure CLI: az login"
        echo ""
        echo "  For API key setup:  ./doctor.sh setup"
        echo "  For Azure AD setup: az login && ./doctor.sh run"
        return 1
    fi

    echo -e "  Auth method: ${GREEN}$auth_method${NC}"
    if [[ "$has_azure_ad" == true ]]; then
        local az_user
        az_user=$(az account show --query "user.name" -o tsv 2>/dev/null)
        local az_sub
        az_sub=$(az account show --query "name" -o tsv 2>/dev/null)
        echo -e "  Azure account: ${GREEN}$az_user${NC} (${az_sub})"
    fi

    # Connection check: attempt a lightweight request to the endpoint
    if [[ -z "$endpoint" ]] || [[ "$endpoint" == *"your-"* ]]; then
        echo -e "${RED}❌ Endpoint not configured. Update AZURE_OPENAI_ENDPOINT in Config/ai-config.local.env${NC}"
        return 1
    fi

    echo -e "  Endpoint: ${GREEN}$endpoint${NC}"
    echo -ne "  Connection: "

    # Build the test URL — try to reach the endpoint root or models list
    local test_url="${endpoint%/}/openai/models?api-version=2024-06-01"
    local http_status=""
    local response_body=""
    local tmp_response
    tmp_response=$(mktemp)
    local curl_args=("-s" "-o" "$tmp_response" "-w" "%{http_code}" "--connect-timeout" "10" "--max-time" "15")

    if [[ "$has_api_key" == true ]]; then
        http_status=$(curl "${curl_args[@]}" -H "api-key: $api_key" "$test_url" 2>/dev/null)
    elif [[ "$has_azure_ad" == true ]]; then
        local token
        token=$(az account get-access-token --resource "https://cognitiveservices.azure.com" --query "accessToken" -o tsv 2>/dev/null)
        if [[ -n "$token" ]]; then
            http_status=$(curl "${curl_args[@]}" -H "Authorization: Bearer $token" "$test_url" 2>/dev/null)
        else
            rm -f "$tmp_response"
            echo -e "${YELLOW}⚠️  Could not obtain Azure AD token for Cognitive Services${NC}"
            echo -e "  ${YELLOW}Try: az login --scope https://cognitiveservices.azure.com/.default${NC}"
            return 1
        fi
    fi

    response_body=$(cat "$tmp_response" 2>/dev/null)
    rm -f "$tmp_response"

    # Extract a human-readable error message from the JSON response (if any)
    local error_msg=""
    if [[ -n "$response_body" ]]; then
        # Try jq first, fall back to grep/sed
        if command -v jq >/dev/null 2>&1; then
            error_msg=$(echo "$response_body" | jq -r '(.error.message // .error.code // .message // empty)' 2>/dev/null)
        fi
        if [[ -z "$error_msg" ]]; then
            error_msg=$(echo "$response_body" | grep -o '"message":"[^"]*"' | head -1 | sed 's/"message":"//;s/"$//')
        fi
    fi

    if [[ -z "$http_status" ]] || [[ "$http_status" == "000" ]]; then
        echo -e "${RED}❌ FAILED (could not reach endpoint)${NC}"
        echo -e "  ${YELLOW}Check that the endpoint URL is correct and accessible from this network.${NC}"
        return 1
    elif [[ "$http_status" == "200" ]]; then
        echo -e "${GREEN}✅ OK (HTTP $http_status)${NC}"
    elif [[ "$http_status" == "401" ]] || [[ "$http_status" == "403" ]]; then
        echo -e "${RED}❌ FAILED (HTTP $http_status - authentication rejected)${NC}"
        if [[ -n "$error_msg" ]]; then
            echo -e "  ${YELLOW}Error: $error_msg${NC}"
        elif [[ -n "$response_body" ]]; then
            echo -e "  ${YELLOW}Response: $response_body${NC}"
        fi
        if [[ "$has_api_key" == true ]]; then
            echo -e "  ${YELLOW}Your API key may be invalid or expired. Update Config/ai-config.local.env.${NC}"
        else
            echo -e "  ${YELLOW}Your Azure AD token lacks permissions. Check RBAC role assignments.${NC}"
        fi
        return 1
    elif [[ "$http_status" == "404" ]]; then
        # 404 on models endpoint is acceptable — the endpoint is reachable
        echo -e "${GREEN}✅ OK (endpoint reachable, HTTP $http_status on models list)${NC}"
    else
        # Other status codes (e.g. 400, 429, 500) — endpoint is reachable but request failed
        echo -e "${RED}❌ FAILED (HTTP $http_status)${NC}"
        if [[ -n "$error_msg" ]]; then
            echo -e "  ${YELLOW}Error: $error_msg${NC}"
        elif [[ -n "$response_body" ]]; then
            echo -e "  ${YELLOW}Response: $response_body${NC}"
        fi
        return 1
    fi

    echo ""

    # Verify model deployments exist
    if ! check_model_deployments; then
        return 1
    fi

    return 0
}

# Function for configuration doctor (original functionality)
run_doctor() {
    echo -e "${BLUE}🏥 Configuration Doctor - COBOL Migration Tool${NC}"
    echo "=============================================="
    echo

    # Check if configuration files exist
    echo -e "${BLUE}📋 Checking Configuration Files...${NC}"
    echo

    config_files_ok=true

    # Check the example that local config is created from
    if [[ -f "$REPO_ROOT/Config/ai-config.env.example" ]]; then
        echo -e "${GREEN}✅ Example configuration found: Config/ai-config.env.example${NC}"
    else
        echo -e "${RED}❌ Missing example configuration: Config/ai-config.env.example${NC}"
        config_files_ok=false
    fi

    # Check local configuration
    if [[ -f "$REPO_ROOT/Config/ai-config.local.env" ]]; then
        echo -e "${GREEN}✅ Local configuration found: Config/ai-config.local.env${NC}"
        local_config_exists=true
    else
        echo -e "${YELLOW}⚠️  Missing local configuration: Config/ai-config.local.env${NC}"
        local_config_exists=false
    fi

    # Check configuration loader
    if [[ -f "$REPO_ROOT/Config/load-config.sh" ]]; then
        echo -e "${GREEN}✅ Configuration loader found: Config/load-config.sh${NC}"
    else
        echo -e "${RED}❌ Missing configuration loader: Config/load-config.sh${NC}"
        config_files_ok=false
    fi

    # Check appsettings.json
    if [[ -f "$REPO_ROOT/Config/appsettings.json" ]]; then
        echo -e "${GREEN}✅ Application settings found: Config/appsettings.json${NC}"
    else
        echo -e "${RED}❌ Missing application settings: Config/appsettings.json${NC}"
        config_files_ok=false
    fi

    echo

    # Check reverse engineering components
    echo -e "${BLUE}🔍 Checking Reverse Engineering Components...${NC}"
    echo

    # Check models
    if [[ -f "$REPO_ROOT/Models/BusinessLogic.cs" ]]; then
        echo -e "${GREEN}✅ BusinessLogic model found${NC}"
    else
        echo -e "${YELLOW}⚠️  Missing BusinessLogic model (optional feature)${NC}"
    fi

    # Check agents
    if [[ -f "$REPO_ROOT/Agents/BusinessLogicExtractorAgent.cs" ]]; then
        echo -e "${GREEN}✅ BusinessLogicExtractorAgent found${NC}"
    else
        echo -e "${YELLOW}⚠️  Missing BusinessLogicExtractorAgent (optional feature)${NC}"
    fi

    # Check process
    if [[ -f "$REPO_ROOT/Processes/ReverseEngineeringProcess.cs" ]]; then
        echo -e "${GREEN}✅ ReverseEngineeringProcess found${NC}"
    else
        echo -e "${YELLOW}⚠️  Missing ReverseEngineeringProcess (optional feature)${NC}"
    fi

    # Check documentation
    if [[ -f "$REPO_ROOT/docs/REVERSE_ENGINEERING_ARCHITECTURE.md" ]]; then
        echo -e "${GREEN}✅ Reverse engineering architecture documentation found${NC}"
    else
        echo -e "${YELLOW}⚠️  Missing reverse engineering architecture documentation${NC}"
    fi

    # Check for generated RE report
    if [[ -f "$REPO_ROOT/output/reverse-engineering-details.md" ]]; then
        echo -e "${GREEN}✅ Generated reverse engineering report found${NC}"
    else
        echo -e "${YELLOW}ℹ️  No generated RE report yet (run reverse engineering first)${NC}"
    fi

    echo

    # If local config doesn't exist, offer to create it
    if [[ "$local_config_exists" == false ]]; then
        echo -e "${YELLOW}🔧 Local Configuration Setup${NC}"
        echo "----------------------------"
        echo "You need a local configuration file with your AI service credentials."
        echo
        read -p "Would you like me to create Config/ai-config.local.env from the template? (y/n): " create_local
        
        if [[ "$create_local" =~ ^[Yy]$ ]]; then
            if [[ -f "$REPO_ROOT/Config/ai-config.env.example" ]]; then
                cp "$REPO_ROOT/Config/ai-config.env.example" "$REPO_ROOT/Config/ai-config.local.env"
                echo -e "${GREEN}✅ Created Config/ai-config.local.env from example${NC}"
                echo -e "${YELLOW}⚠️  You must edit this file with your actual AI service credentials before running the migration tool.${NC}"
                local_config_exists=true
            else
                echo -e "${RED}❌ Example file not found: Config/ai-config.env.example${NC}"
            fi
        fi
        echo
    fi

    # Load and validate configuration if local config exists
    if [[ "$local_config_exists" == true ]]; then
        echo -e "${BLUE}🔍 Validating Configuration Content...${NC}"
        echo
        
        # Source the configuration loader
        if load_configuration && load_ai_config 2>/dev/null; then
            
            # Check required variables
            config_valid=true

            # Detect provider
            local service_type="${AZURE_OPENAI_SERVICE_TYPE}"
            echo -e "${CYAN}Provider:${NC}"
            if [[ "$service_type" == "GitHubCopilot" ]]; then
                echo -e "  ${GREEN}✅ GitHub Copilot SDK${NC}"

                # Check copilot CLI
                if command -v copilot >/dev/null 2>&1; then
                    echo -e "  ${GREEN}✅ Copilot CLI found in PATH${NC}"
                    check_copilot_cli_versions "  "
                else
                    echo -e "  ${RED}❌ 'copilot' CLI not found in PATH${NC}"
                    echo -e "  ${YELLOW}   Install: https://docs.github.com/en/copilot/how-tos/set-up/install-copilot-cli${NC}"
                    config_valid=false
                fi

                # Check model IDs
                echo ""
                echo -e "${CYAN}Models:${NC}"
                local model_id="${AISETTINGS__MODELID}"
                if [[ -n "$model_id" ]]; then
                    echo -e "  ${GREEN}✅ Code Model: $model_id${NC}"
                else
                    echo -e "  ${RED}❌ AISETTINGS__MODELID is not set${NC}"
                    config_valid=false
                fi

                local chat_model="${AISETTINGS__CHATMODELID}"
                if [[ -n "$chat_model" ]]; then
                    echo -e "  ${GREEN}✅ Chat Model: $chat_model${NC}"
                else
                    echo -e "  ${YELLOW}⚠️  AISETTINGS__CHATMODELID not set (will use code model)${NC}"
                fi

            else
                echo -e "  ${GREEN}✅ ${service_type:-AzureOpenAI}${NC}"

                # --- Core: Endpoint (required for Azure OpenAI) ---
                echo ""
                echo -e "${CYAN}Endpoint:${NC}"
                endpoint_val="${AZURE_OPENAI_ENDPOINT}"
                if [[ -z "$endpoint_val" ]]; then
                    echo -e "  ${RED}❌ AZURE_OPENAI_ENDPOINT is not set${NC}"
                    config_valid=false
                elif [[ "$endpoint_val" == *"your-"* ]] || [[ "$endpoint_val" == *"placeholder"* ]]; then
                    echo -e "  ${YELLOW}⚠️  AZURE_OPENAI_ENDPOINT contains placeholder: $endpoint_val${NC}"
                    config_valid=false
                else
                    echo -e "  ${GREEN}✅ AZURE_OPENAI_ENDPOINT: $endpoint_val${NC}"
                fi
                echo

                # --- Authentication ---
                echo -e "${CYAN}Authentication:${NC}"
                api_key_val="${AZURE_OPENAI_API_KEY}"
                if [[ -n "$api_key_val" ]] && [[ "$api_key_val" != *"your-"* ]] && [[ "$api_key_val" != *"placeholder"* ]] && [[ "$api_key_val" != *"key-placeholder"* ]]; then
                    masked_key="${api_key_val:0:4}...${api_key_val: -4}"
                    echo -e "  ${GREEN}✅ API Key: $masked_key${NC}"
                elif command -v az >/dev/null 2>&1 && az account show >/dev/null 2>&1; then
                    local az_user
                    az_user=$(az account show --query "user.name" -o tsv 2>/dev/null)
                    echo -e "  ${GREEN}✅ Azure AD (Entra ID): $az_user${NC}"
                else
                    echo -e "  ${RED}❌ No valid auth: set API key in ai-config.local.env or run 'az login'${NC}"
                    config_valid=false
                fi
            fi
            echo

            # --- Code Model (Responses API - used by migration agents) ---
            echo -e "${CYAN}Code Model (migration agents):${NC}"
            code_vars=("AISETTINGS__DEPLOYMENTNAME" "AISETTINGS__MODELID")
            for var in "${code_vars[@]}"; do
                value="${!var}"
                if [[ -z "$value" ]]; then
                    echo -e "  ${RED}❌ $var is not set${NC}"
                    config_valid=false
                elif [[ "$value" == *"your-"* ]] || [[ "$value" == *"placeholder"* ]]; then
                    echo -e "  ${YELLOW}⚠️  $var contains placeholder: $value${NC}"
                    config_valid=false
                else
                    echo -e "  ${GREEN}✅ $var: $value${NC}"
                fi
            done
            echo

            # --- Chat Model (Chat Completions API - used by portal & reports) ---
            echo -e "${CYAN}Chat Model (portal & reports):${NC}"
            chat_vars=("AISETTINGS__CHATDEPLOYMENTNAME" "AISETTINGS__CHATMODELID")
            for var in "${chat_vars[@]}"; do
                value="${!var}"
                if [[ -z "$value" ]]; then
                    echo -e "  ${YELLOW}⚠️  $var is not set (will fall back to code model)${NC}"
                else
                    echo -e "  ${GREEN}✅ $var: $value${NC}"
                fi
            done

            # --- Agent-specific model overrides (optional) ---
            echo
            echo -e "${CYAN}Agent model overrides (optional):${NC}"
            agent_vars=("AZURE_OPENAI_COBOL_ANALYZER_MODEL" "AZURE_OPENAI_JAVA_CONVERTER_MODEL" "AZURE_OPENAI_DEPENDENCY_MAPPER_MODEL" "AZURE_OPENAI_UNIT_TEST_MODEL")
            for var in "${agent_vars[@]}"; do
                value="${!var}"
                if [[ -n "$value" ]]; then
                    echo -e "  ${GREEN}✅ $var: $value${NC}"
                else
                    echo -e "  ${BLUE}ℹ️  $var: (defaults to code model)${NC}"
                fi
            done
            
            echo
            
            if [[ "$config_valid" == true ]]; then
                echo -e "${GREEN}🎉 Configuration validation successful!${NC}"
                echo
                echo "Your configuration is ready to use. You can now run:"
                echo "  ./doctor.sh run"
                echo "  ./doctor.sh test"
                echo "  dotnet run"
            else
                echo -e "${YELLOW}⚠️  Configuration needs attention${NC}"
                echo
                echo "Next steps:"
                echo "1. Edit Config/ai-config.local.env"
                echo "2. Replace template placeholders with your actual AI service credentials"
                echo "3. Run this doctor script again to validate"
                echo
                echo "Need help? Run: ./doctor.sh setup"
            fi
        else
            echo -e "${RED}❌ Failed to load configuration${NC}"
        fi
    fi

    check_neo4j_graphs || true

    echo
    echo -e "${BLUE}🔧 Available Commands${NC}"
    echo "===================="
    echo "• ./doctor.sh setup         - Interactive configuration setup"
    echo "• ./doctor.sh test          - Full system validation"
    echo "• ./doctor.sh run           - Start migration"
    echo "• ./doctor.sh reverse-eng   - Run reverse engineering only"
    echo "• ./doctor.sh portal        - Start the web portal"
    echo ""
    echo -e "${BLUE}📄 Documentation${NC}"
    echo "=================="
    echo "• output/reverse-engineering-details.md - Generated business logic report"
    echo ""
    echo -e "${BLUE}🌐 Portal Documentation${NC}"
    echo "========================"
    echo "• Start portal: ./doctor.sh portal (or cd McpChatWeb && dotnet run)"

    echo
    echo -e "${BLUE}💡 Troubleshooting Tips${NC}"
    echo "======================"
    echo "• Make sure your AI service endpoint is deployed and accessible"
    echo "• Verify your model deployment names match your provider setup"
    echo "• Check that your API key has proper permissions (or Azure AD login is active)"
    echo "• Ensure your endpoint URL is correct (should end with /)"

    echo
    echo "Configuration doctor completed!"
}

# Function to generate migration report
generate_migration_report() {
    echo -e "${BLUE}📝 Generating Migration Report...${NC}"
    
    if ! resolve_sqlite3; then
        echo -e "${RED}❌ sqlite3 is not installed. Install it to generate reports.${NC}"
        echo -e "${YELLOW}   macOS:   brew install sqlite3${NC}"
        echo -e "${YELLOW}   Linux:   sudo apt install sqlite3${NC}"
        echo -e "${YELLOW}   Windows: winget install SQLite.SQLite  (then restart your terminal)${NC}"
        return 1
    fi

    local db_path="$REPO_ROOT/Data/migration.db"
    
    if [ ! -f "$db_path" ]; then
        echo -e "${RED}❌ Migration database not found at: $db_path${NC}"
        return 1
    fi
    
    # Get the latest run ID
    local run_id=$($SQLITE3_CMD "$db_path" "SELECT MAX(run_id) FROM cobol_files;")
    
    if [ -z "$run_id" ]; then
        echo -e "${RED}❌ No migration runs found in database${NC}"
        return 1
    fi
    
    echo -e "${GREEN}✅ Found run ID: $run_id${NC}"
    echo "Generating comprehensive report..."
    
    local output_dir="$REPO_ROOT/output"
    local report_file="$output_dir/migration_report_run_${run_id}.md"
    
    # Generate the report using SQLite queries
    {
        echo "# COBOL Migration Report - Run $run_id"
        echo ""
        echo "**Generated:** $(date '+%Y-%m-%d %H:%M:%S')"
        echo ""
        echo "---"
        echo ""
        
        echo "## 📊 Migration Summary"
        echo ""
        
        $SQLITE3_CMD "$db_path" <<SQL
.mode list
.headers off
SELECT '- **Total COBOL Files:** ' || COUNT(DISTINCT file_name) FROM cobol_files WHERE run_id = $run_id;
SELECT '- **Programs (.cbl):** ' || COUNT(DISTINCT file_name) FROM cobol_files WHERE run_id = $run_id AND file_name LIKE '%.cbl';
SELECT '- **Copybooks (.cpy/.dcl):** ' || COUNT(DISTINCT file_name) FROM cobol_files WHERE run_id = $run_id AND (file_name LIKE '%.cpy' OR file_name LIKE '%.dcl');
SQL
        
        echo ""
        
        $SQLITE3_CMD "$db_path" <<SQL
.mode list
.headers off
SELECT '- **Total Dependencies:** ' || COUNT(*) FROM dependencies WHERE run_id = $run_id;
SELECT '  - CALL: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'CALL';
SELECT '  - COPY: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'COPY';
SELECT '  - PERFORM: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'PERFORM';
SELECT '  - EXEC: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'EXEC';
SELECT '  - READ: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'READ';
SELECT '  - WRITE: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'WRITE';
SELECT '  - OPEN: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'OPEN';
SELECT '  - CLOSE: ' || COUNT(*) FROM dependencies WHERE run_id = $run_id AND dependency_type = 'CLOSE';
SQL
        
        echo ""
        echo "---"
        echo ""
        
        echo "## 📁 File Inventory"
        echo ""
        
        $SQLITE3_CMD "$db_path" <<SQL
.mode markdown
.headers on
SELECT file_name AS 'File Name', file_path AS 'Path', is_copybook AS 'Is Copybook'
FROM cobol_files 
WHERE run_id = $run_id
ORDER BY file_name;
SQL
        
        echo ""
        echo "---"
        echo ""
        
        echo "## 🔗 Dependency Relationships"
        echo ""
        
        $SQLITE3_CMD "$db_path" <<SQL
.mode markdown
.headers on
SELECT source_file AS 'Source', target_file AS 'Target', dependency_type AS 'Type', 
       COALESCE(line_number, '') AS 'Line', COALESCE(context, '') AS 'Context'
FROM dependencies 
WHERE run_id = $run_id
ORDER BY source_file, dependency_type, target_file;
SQL
        
        echo ""
        echo "---"
        echo ""
        echo "*Report generated by COBOL Migration Tool*"
        
    } > "$report_file"
    
    echo -e "${GREEN}✅ Report generated successfully!${NC}"
    echo -e "${CYAN}📄 Location: $report_file${NC}"
}

prepare_bind_directories() {
    local uid gid relative path ancestor reply
    uid="$(id -u)" || return 1
    gid="$(id -g)" || return 1

    for relative in Data Logs Config; do
        path="$REPO_ROOT/$relative"
        ancestor="$path"
        # Privileged repairs must not follow bind paths outside this checkout.
        while [[ "$ancestor" != "$REPO_ROOT" ]]; do
            if [[ -L "$ancestor" ]]; then
                echo "Cannot prepare a symlinked bind path: $ancestor. Prepare it manually." >&2
                return 1
            fi
            ancestor="${ancestor%/*}"
        done

        case "$relative" in
            Data|Config)
                if [[ ! -d "$path" ]]; then
                    echo "Repository-provided bind directory is missing: $path. Restore it from the repository; setup will not create an empty replacement." >&2
                    return 1
                fi
                ;;
            *)
                if ! mkdir -p "$path"; then
                    echo "Cannot create bind directory: $path. Check its parent directory permissions." >&2
                    return 1
                fi
                ;;
        esac

        if [[ ! -O "$path" || ! -r "$path" || ! -w "$path" || ! -x "$path" ]]; then
            echo "Directory needs ownership or access repair: $path"
            echo "Only this directory will change; existing files and subdirectories are left untouched."
            if ! read -r -p "Repair for host user $uid:$gid? [y/N]: " reply ||
                [[ ! "$reply" =~ ^[Yy]$ ]]; then
                echo "Directory preparation stopped without repairing: $path" >&2
                return 1
            fi
            if [[ ! -O "$path" ]]; then
                if ! command -v sudo >/dev/null 2>&1; then
                    echo "sudo is required to change ownership of: $path" >&2
                    return 1
                fi
                if ! sudo chown "$uid:$gid" "$path"; then
                    echo "Cannot change bind directory ownership: $path" >&2
                    return 1
                fi
            fi
            if ! chmod u+rwx "$path"; then
                echo "Cannot grant host-user access to bind directory: $path" >&2
                return 1
            fi
        fi

        if [[ ! -O "$path" || ! -r "$path" || ! -w "$path" || ! -x "$path" ]]; then
            echo "Bind directory is still not accessible to host user $uid:$gid: $path" >&2
            return 1
        fi
    done
    echo -e "${GREEN}✅ Docker bind folders ready${NC}"
    echo ""
}

run_setup() {
    echo -e "${CYAN}🚀 COBOL to Java Migration Tool - Setup${NC}"
    echo "========================================"
    echo ""

    prepare_bind_directories || return 1

    # Check if local config already exists
    LOCAL_CONFIG="$REPO_ROOT/Config/ai-config.local.env"
    if [ -f "$LOCAL_CONFIG" ]; then
        echo -e "${YELLOW}⚠️  Local configuration already exists:${NC} $LOCAL_CONFIG"
        echo ""
        read -p "Do you want to overwrite it? (y/N): " -r
        echo ""
        if [[ ! $REPLY =~ ^[Yy]$ ]]; then
            echo -e "${BLUE}ℹ️  Setup cancelled. Your existing configuration is preserved.${NC}"
            return 0
        fi
    fi

    # Create local config from template
    echo -e "${BLUE}📁 Creating local configuration file...${NC}"
    TEMPLATE_CONFIG="$REPO_ROOT/Config/ai-config.env.example"

    if [ ! -f "$TEMPLATE_CONFIG" ]; then
        echo -e "${RED}❌ Example configuration file not found: $TEMPLATE_CONFIG${NC}"
        return 1
    fi

    SETUP_PREVIOUS_CONFIG=""
    if [[ -f "$LOCAL_CONFIG" ]]; then
        SETUP_PREVIOUS_CONFIG="$(mktemp)"
        cp "$LOCAL_CONFIG" "$SETUP_PREVIOUS_CONFIG"
        trap 'rm -f "$SETUP_PREVIOUS_CONFIG"; trap - RETURN' RETURN
    fi

    cp "$TEMPLATE_CONFIG" "$LOCAL_CONFIG"
    echo -e "${GREEN}✅ Created: $LOCAL_CONFIG${NC}"
    echo ""

    # Interactive configuration
    echo -e "${BLUE}🔧 Interactive Configuration Setup${NC}"
    echo "=================================="
    echo ""

    # Provider selection
    echo "Select your AI provider:"
    echo -e "  ${GREEN}1)${NC} Azure OpenAI / Azure AI Foundry (default)"
    echo -e "  ${GREEN}2)${NC} GitHub Copilot SDK (requires Copilot CLI in PATH)"
    echo ""
    read -p "Choice [1]: " provider_choice
    provider_choice=${provider_choice:-1}
    echo ""

    if [[ "$provider_choice" == "2" ]]; then
        # --- GitHub Copilot SDK setup ---
        echo -e "${BLUE}🐙 GitHub Copilot SDK Configuration${NC}"
        echo ""

        # Verify copilot CLI is available
        if ! command -v copilot >/dev/null 2>&1; then
            echo -e "${RED}❌ 'copilot' CLI not found in PATH.${NC}"
            echo -e "${YELLOW}   Install it: https://docs.github.com/en/copilot/how-tos/set-up/install-copilot-cli${NC}"
            return 1
        fi
        echo -e "${GREEN}✅ Copilot CLI found in PATH${NC}"
        echo ""

        # GitHub host selection
        echo -e "${BOLD}${BLUE}GitHub Host${NC}"
        echo -e "  ${GREEN}1)${NC} github.com (default)"
        echo -e "  ${GREEN}2)${NC} GitHub Data Residency (custom host)"
        echo ""
        read -p "Choice [1]: " gh_host_choice
        gh_host_choice=${gh_host_choice:-1}
        echo ""

        if [[ "$gh_host_choice" == "2" ]]; then
            read -p "Enter your GitHub host (e.g., github.yourcompany.ghe.com): " custom_gh_host
            if [[ -n "$custom_gh_host" ]]; then
                # Strip protocol prefix if provided
                custom_gh_host="${custom_gh_host#https://}"
                custom_gh_host="${custom_gh_host#http://}"
                # Strip trailing slash
                custom_gh_host="${custom_gh_host%/}"
                GITHUB_HOST="$custom_gh_host"
            else
                echo -e "${YELLOW}⚠️  No host provided, defaulting to github.com${NC}"
            fi
        fi
        echo -e "${GREEN}✅ GitHub host: ${GITHUB_HOST}${NC}"
        echo ""

        # Check the CLI version before auth, so an update does not interrupt the login
        check_copilot_cli_versions
        echo -e "${BLUE}ℹ️  Keep both current: 'git pull' brings this app's Copilot SDK updates, 'copilot update' updates the CLI.${NC}"
        echo ""

        # Authentication method selection
        echo -e "${BLUE}🔐 How do you want to authenticate?${NC}"
        echo -e "  ${GREEN}1)${NC} Copilot CLI sign-in (copilot login) (default)"
        echo -e "  ${GREEN}2)${NC} Fine-grained personal access token"
        echo ""
        read -p "Choice [1]: " auth_choice
        auth_choice=${auth_choice:-1}
        echo ""

        local ghcp_token=""

        if [[ "$auth_choice" == "2" ]]; then
            # --- PAT authentication ---
            echo -e "${BLUE}🔑 Fine-grained personal access token${NC}"
            echo ""
            echo -e "${YELLOW}Create a fine-grained token on your personal account with this permission:${NC}"
            echo "    • Account permissions → Copilot Requests (read)"
            echo -e "${YELLOW}Classic tokens (ghp_) do not work with GitHub Copilot.${NC}"
            echo ""
            echo -e "${YELLOW}Create one at: https://${GITHUB_HOST}/settings/personal-access-tokens/new${NC}"
            echo ""
            # Read from /dev/tty explicitly to ensure correct capture in all terminal environments
            echo -n "Please provide the token and press Enter: "
            read -s ghcp_token < /dev/tty
            echo ""
            ghcp_token="$(printf '%s' "$ghcp_token" | tr -d '[:space:]')"

            if [[ -z "$ghcp_token" ]]; then
                echo -e "${RED}❌ No token provided. Aborting.${NC}"
                return 1
            fi
            if [[ "$ghcp_token" == ghp_* ]]; then
                echo -e "${RED}❌ That is a classic token (ghp_). Copilot needs a fine-grained token (github_pat_) with the 'Copilot Requests' permission.${NC}"
                return 1
            fi

            echo -e "${GREEN}✅ PAT received: ${ghcp_token:0:4}...${ghcp_token: -4}${NC}"
        else
            # --- CLI authentication (existing flow) ---
            echo -e "${BLUE}🔐 Authenticating with GitHub Copilot...${NC}"
            echo ""
            if ! copilot login --host "https://${GITHUB_HOST}"; then
                echo ""
                echo -e "${RED}❌ Authentication failed. Please try again.${NC}"
                return 1
            fi
            echo ""
            echo -e "${GREEN}✅ Authentication successful!${NC}"
            local ambient_vars=""
            [[ -n "${GH_TOKEN:-}" ]] && ambient_vars+=" GH_TOKEN"
            [[ -n "${GITHUB_TOKEN:-}" ]] && ambient_vars+=" GITHUB_TOKEN"
            [[ -n "${COPILOT_GITHUB_TOKEN:-}" ]] && ambient_vars+=" COPILOT_GITHUB_TOKEN"
            if [[ -n "$ambient_vars" ]]; then
                echo -e "${YELLOW}ℹ️  Your shell sets${ambient_vars}. The Copilot CLI would normally prefer these over 'copilot login';${NC}"
                echo -e "${YELLOW}   this project sets COPILOT_AUTH=login, so they are ignored for its Copilot calls.${NC}"
            fi
        fi
        echo ""
        local copilot_auth_mode="login"
        [[ -n "$ghcp_token" ]] && copilot_auth_mode="token"

        # Get available models from GitHub Copilot (user-specific)
        echo -e "${BLUE}📋 Fetching available models for your account...${NC}"
        echo ""
        local models_raw list_output
        # Run list-models and extract only "  • model-id" lines
        list_output=$(COPILOT_AUTH="$copilot_auth_mode" COPILOT_GITHUB_TOKEN="$ghcp_token" \
            "$DOTNET_CMD" run --project "$REPO_ROOT/CobolToQuarkusMigration.csproj" -- list-models 2>&1)
        models_raw=$(printf '%s\n' "$list_output" | grep '•' | sed 's/.*•[[:space:]]*//' | awk '!seen[$0]++')

        # Fallback to copilot CLI static list if SDK call fails
        if [[ -z "$models_raw" ]]; then
            echo -e "${YELLOW}⚠️  Could not fetch user-specific models, falling back to CLI model list${NC}"
            local reason
            reason=$(printf '%s\n' "$list_output" | grep -E 'error|Error|failed|Failed' | grep -v 'warning' | head -3)
            [[ -n "$reason" ]] && printf '%s\n' "$reason" | cut -c1-240 | sed 's/^/   /'
            if printf '%s\n' "$list_output" | grep -q 'MSB3923'; then
                echo -e "${YELLOW}   The build could not download the Copilot CLI. See docs/building-behind-an-npm-registry-block.md.${NC}"
            fi
            models_raw=$(copilot --model invalid 2>&1 | grep -o 'Allowed choices are .*' | sed 's/Allowed choices are //' | tr ',' '\n' | sed 's/[[:space:]]*//g' | sed 's/\.$//')
        fi

        local models=()
        while IFS= read -r model; do
            [[ -n "$model" ]] && models+=("$model")
        done <<< "$models_raw"

        # --- Step 1: Chat Model Selection ---
        echo -e "${BOLD}${BLUE}Step 1: Chat Model${NC}"
        echo -e "${CYAN}The chat model handles analysis, reasoning, and conversation tasks —${NC}"
        echo -e "${CYAN}reverse engineering COBOL logic, extracting business rules, and planning${NC}"
        echo -e "${CYAN}the migration strategy. A strong reasoning model works best here.${NC}"
        echo ""

        if [[ ${#models[@]} -gt 0 ]]; then
            local i=1
            for m in "${models[@]}"; do
                echo "  $i) $m"
                ((i++))
            done
            echo ""
            echo -e "${YELLOW}Note: Model availability depends on your GitHub Copilot plan.${NC}"
            echo ""
            read -p "Select chat model [1-${#models[@]}] (default: 1): " chat_choice
            chat_choice=${chat_choice:-1}

            if [[ "$chat_choice" =~ ^[0-9]+$ ]] && (( chat_choice >= 1 && chat_choice <= ${#models[@]} )); then
                ghcp_chat_model="${models[$((chat_choice - 1))]}"
            else
                echo -e "${RED}Invalid selection, using default: ${models[0]}${NC}"
                ghcp_chat_model="${models[0]}"
            fi
        else
            read -p "Chat model name (default: claude-sonnet-4): " ghcp_chat_model
            ghcp_chat_model=${ghcp_chat_model:-claude-sonnet-4}
        fi

        echo ""
        echo -e "${GREEN}✅ Chat model: $ghcp_chat_model${NC}"
        echo ""

        # --- Step 2: Code Model Selection ---
        echo -e "${BOLD}${BLUE}Step 2: Code Model${NC}"
        echo -e "${CYAN}The code model generates the actual Java/C# source code from COBOL.${NC}"
        echo -e "${CYAN}It writes classes, methods, and tests. A model optimized for code${NC}"
        echo -e "${CYAN}generation can improve output quality and compilation success rates.${NC}"
        echo ""
        read -p "Use a different model for code generation? (y/N): " -r
        echo ""

        if [[ $REPLY =~ ^[Yy]$ ]]; then
            echo ""
            if [[ ${#models[@]} -gt 0 ]]; then
                local j=1
                for m in "${models[@]}"; do
                    echo "  $j) $m"
                    ((j++))
                done
                echo ""
                read -p "Select code model [1-${#models[@]}] (default: 1): " code_choice
                code_choice=${code_choice:-1}

                if [[ "$code_choice" =~ ^[0-9]+$ ]] && (( code_choice >= 1 && code_choice <= ${#models[@]} )); then
                    ghcp_code_model="${models[$((code_choice - 1))]}"
                else
                    echo -e "${RED}Invalid selection, using default: ${models[0]}${NC}"
                    ghcp_code_model="${models[0]}"
                fi
            else
                read -p "Code model name (default: claude-sonnet-4): " ghcp_code_model
                ghcp_code_model=${ghcp_code_model:-claude-sonnet-4}
            fi
        else
            ghcp_code_model="$ghcp_chat_model"
            echo -e "${CYAN}⏭️  Skipped — using chat model ${BOLD}$ghcp_chat_model${NC}${CYAN} for code generation too${NC}"
        fi

        echo ""
        echo -e "${GREEN}✅ Chat model: $ghcp_chat_model${NC}"
        echo -e "${GREEN}✅ Code model: $ghcp_code_model${NC}"

        # Preserve anything already configured: these values may be the only ones that open
        # the existing Neo4j volumes, and setup rewrites this file wholesale.
        local existing_neo4j existing_source
        # Read from the snapshot: the live file is already the template at this point.
        existing_neo4j=$(read_local_config_value NEO4J_PASSWORD "${SETUP_PREVIOUS_CONFIG:-/dev/null}")
        existing_source=$(read_local_config_value COBOL_SOURCE_FOLDER "${SETUP_PREVIOUS_CONFIG:-/dev/null}")

        local neo4j_password="${existing_neo4j:-cobol-rekt-2026}"
        local source_folder="${existing_source:-source}"

        if [[ -n "$existing_neo4j" || -n "$existing_source" ]]; then
            echo -e "${BLUE}  Keeping existing Neo4j and source settings from $(basename "$LOCAL_CONFIG")${NC}"
        fi

        # Write local config for GitHub Copilot
        cat > "$LOCAL_CONFIG" <<EOF
# =============================================================================
# GitHub Copilot SDK Configuration
# =============================================================================
# This configuration uses the GitHub Copilot SDK instead of Azure OpenAI.
# Auth: COPILOT_AUTH (below) - 'copilot login' or a fine-grained token in COPILOT_GITHUB_TOKEN.
# =============================================================================

# Provider
AZURE_OPENAI_SERVICE_TYPE="GitHubCopilot"

# Model Selection
_CHAT_MODEL="$ghcp_chat_model"
_CODE_MODEL="$ghcp_code_model"

# System mapping (model IDs for the application)
# Two naming schemes are required and neither is redundant: the CLI reads AZURE_OPENAI_*
# explicitly, while the portal is ASP.NET Core and binds AISETTINGS__* automatically. The CLI
# never calls AddEnvironmentVariables(), so an AISETTINGS__ value alone is invisible to it and
# the tracked appsettings.json default silently wins instead.
AZURE_OPENAI_MODEL_ID="\$_CODE_MODEL"
AZURE_OPENAI_DEPLOYMENT_NAME="\$_CODE_MODEL"
AZURE_OPENAI_CHAT_MODEL_ID="\$_CHAT_MODEL"
AZURE_OPENAI_CHAT_DEPLOYMENT_NAME="\$_CHAT_MODEL"
AISETTINGS__MODELID="\$_CODE_MODEL"
AISETTINGS__DEPLOYMENTNAME="\$_CODE_MODEL"
AISETTINGS__CHATMODELID="\$_CHAT_MODEL"
AISETTINGS__CHATDEPLOYMENTNAME="\$_CHAT_MODEL"

# Not needed for Copilot SDK but set to avoid validation errors
AZURE_OPENAI_ENDPOINT="https://copilot-sdk-placeholder"
AISETTINGS__ENDPOINT="https://copilot-sdk-placeholder"
AISETTINGS__CHATENDPOINT="https://copilot-sdk-placeholder"

# Neo4j local development credentials
# Username: neo4j
# NOT FOR PRODUCTION, ENSURE TO CHANGE PASSWORD
#
# One instance holds the migration and REKT graphs (default bolt 7687). Neo4j fixes the
# password in its data volume the first time it starts, so this must match the volume that
# already exists. Re-running setup keeps whatever is set here.
NEO4J_PASSWORD="$neo4j_password"

# The parser reads this folder and the portal resolves the estate through it; they must agree.
COBOL_SOURCE_FOLDER="$source_folder"
EOF

        # Append GitHub host if not default
        if [[ "$GITHUB_HOST" != "github.com" ]]; then
            cat >> "$LOCAL_CONFIG" <<EOF

# GitHub Data Residency host
GITHUB_HOST="$GITHUB_HOST"
EOF
        fi

        cat >> "$LOCAL_CONFIG" <<EOF

# GitHub Copilot authentication: login = 'copilot login' (GH_TOKEN/GITHUB_TOKEN ignored),
# token = COPILOT_GITHUB_TOKEN below
COPILOT_AUTH="$copilot_auth_mode"
EOF
        if [[ -n "$ghcp_token" ]]; then
            cat >> "$LOCAL_CONFIG" <<EOF
# Fine-grained token with the 'Copilot Requests' permission
COPILOT_GITHUB_TOKEN="$ghcp_token"
EOF
        fi

        restore_unowned_config_keys "$SETUP_PREVIOUS_CONFIG" "$LOCAL_CONFIG"

        echo ""
        echo -e "${GREEN}✅ GitHub Copilot SDK configuration written!${NC}"
        echo -e "   Config file: ${BLUE}$LOCAL_CONFIG${NC}"
        echo ""
        ensure_neo4j_image || return 1
        echo ""
        echo -e "${BLUE}Next steps:${NC}"
        echo "1. Run: ./doctor.sh test"
        echo "2. Run: ./doctor.sh run"
        return 0
    fi

    # --- Azure OpenAI setup (original flow) ---
    echo "Please provide your AI service configuration details:"
    echo ""

    # Get AI Endpoint
    read -p "AI Endpoint (e.g., https://your-resource.openai.azure.com/): " endpoint
    if [[ -n "$endpoint" ]]; then
        # Checked by shape, not by calling it: a request would have to cross the customer's
        # proxy and TLS inspection, so a blocked call says nothing about whether the value is
        # right. Warn rather than reject, since only the resource itself knows what it accepts.
        if [[ "$endpoint" == *"/api/projects/"* ]]; then
            echo -e "${YELLOW}⚠️  That looks like an AI Foundry project URL.${NC}"
            echo -e "${YELLOW}   The Azure OpenAI client expects the resource root, and a project${NC}"
            echo -e "${YELLOW}   path returns 401 on every call.${NC}"
            local suggested="${endpoint%%/api/projects/*}/"
            read -p "   Use ${suggested} instead? [Y/n]: " use_root
            [[ ! "$use_root" =~ ^[Nn]$ ]] && endpoint="$suggested"
        elif [[ "$endpoint" != https://* ]]; then
            echo -e "${YELLOW}⚠️  Endpoint does not start with https:// — check it is the full URL.${NC}"
        fi

        # Ensure endpoint ends with /
        [[ "${endpoint}" != */ ]] && endpoint="${endpoint}/"
        sed -i.bak "s|_MAIN_ENDPOINT=\".*\"|_MAIN_ENDPOINT=\"$endpoint\"|" "$LOCAL_CONFIG"
        echo -e "${GREEN}✅ Endpoint: $endpoint${NC}"
    fi

    # Get API Key
    read -s -p "API Key (leave empty for Azure AD/Entra ID auth): " api_key
    echo ""
    if [[ -n "$api_key" ]]; then
        sed -i.bak "s|_MAIN_API_KEY=\".*\"|_MAIN_API_KEY=\"$api_key\"|" "$LOCAL_CONFIG"
    else
        # Clear it rather than leaving the previous value in place. The client only falls back
        # to Entra ID when the key is empty, so a leftover key or the template placeholder is
        # used as a credential and every call fails with 401 while this message claims otherwise.
        sed -i.bak "s|_MAIN_API_KEY=\".*\"|_MAIN_API_KEY=\"\"|" "$LOCAL_CONFIG"
        echo -e "${BLUE}ℹ️  No API key set — will use Azure AD (Entra ID) via 'az login'.${NC}"
        echo -e "${BLUE}   Make sure you have the 'Cognitive Services OpenAI User' role.${NC}"
        echo -e "${BLUE}   See: docs/az-login-auth-guide.md for details.${NC}"
    fi

    # Get Chat Model Deployment Name
    # Prompted like the code model: it was previously left at whatever the file already held,
    # so a stale deployment name survived setup and was used without ever being shown.
    local existing_chat_model
    existing_chat_model=$(read_local_config_value _CHAT_MODEL "${SETUP_PREVIOUS_CONFIG:-/dev/null}")
    read -p "Chat Model Deployment Name (default: ${existing_chat_model:-gpt-4o}): " chat_model
    chat_model=${chat_model:-${existing_chat_model:-gpt-4o}}
    sed -i.bak "s|_CHAT_MODEL=\".*\"|_CHAT_MODEL=\"$chat_model\"|" "$LOCAL_CONFIG"

    # Get Code Model Deployment Name
    read -p "Code Model Deployment Name (default: gpt-5.1-codex-mini): " code_model
    code_model=${code_model:-gpt-5.1-codex-mini}
    sed -i.bak "s|_CODE_MODEL=\".*\"|_CODE_MODEL=\"$code_model\"|" "$LOCAL_CONFIG"

    # Clean up backup file
    rm -f "$LOCAL_CONFIG.bak"
    restore_unowned_config_keys "$SETUP_PREVIOUS_CONFIG" "$LOCAL_CONFIG"

    echo ""
    echo -e "${GREEN}✅ Configuration completed!${NC}"
    echo ""
    ensure_neo4j_image || return 1
    echo ""
    echo -e "${BLUE}🔍 Testing configuration...${NC}"
    
    # Test the configuration
    if load_configuration && load_ai_config 2>/dev/null; then
        echo -e "${GREEN}✅ Configuration loaded successfully!${NC}"
        echo ""
        echo -e "${BLUE}Next steps:${NC}"
        echo "1. Run: ./doctor.sh test    # Test system dependencies"
        echo "2. Run: ./doctor.sh run     # Start migration"
        echo ""
        echo "Your configuration is ready to use!"
    else
        echo -e "${RED}❌ Configuration test failed${NC}"
        echo "Please check your settings and try again."
    fi
}

# Function for comprehensive testing
run_test() {
    echo -e "${BOLD}${BLUE}COBOL to Java Quarkus Migration Tool - Test Suite${NC}"
    echo "=================================================="

    echo -e "${BLUE}Using dotnet CLI:${NC} $DOTNET_CMD"

    # Load configuration
    echo "🔧 Loading AI configuration..."
    if ! load_configuration; then
        echo -e "${RED}❌ Failed to load configuration system${NC}"
        return 1
    fi

    echo ""
    echo "Testing Configuration:"
    echo "====================="

    if load_ai_config; then
        echo ""
        echo -e "${GREEN}✅ Configuration loaded successfully!${NC}"
        echo ""
        echo "Configuration Summary:"
        show_config_summary 2>/dev/null || echo "Configuration details loaded"
    else
        echo ""
        echo -e "${RED}❌ Configuration loading failed!${NC}"
        echo ""
        echo "To fix this:"
        echo "1. Run: ./doctor.sh setup"
        echo "2. Edit Config/ai-config.local.env with your AI service credentials"
        echo "3. Run this test again"
        return 1
    fi

    # Check .NET version
    echo ""
    echo "Checking .NET version..."
    dotnet_version=$("$DOTNET_CMD" --version 2>/dev/null)
    if [ $? -eq 0 ]; then
        echo -e "${GREEN}✅ .NET version: $dotnet_version${NC}"
        
        # Check if it's .NET 10.0 or higher
        major_version=$(echo $dotnet_version | cut -d. -f1)
        if [ "$major_version" -ge 10 ]; then
            echo -e "${GREEN}✅ .NET 10.0+ requirement satisfied${NC}"
        else
            echo -e "${YELLOW}⚠️  Warning: .NET 10.0+ recommended (current: $dotnet_version)${NC}"
        fi
    else
        echo -e "${RED}❌ .NET is not installed or not in PATH${NC}"
        return 1
    fi

    # Build project
    echo ""
    echo "Building project and restoring packages..."
    echo "="
    if timeout 30s "$DOTNET_CMD" build "$REPO_ROOT/CobolToQuarkusMigration.csproj" --no-restore --verbosity quiet 2>/dev/null || "$DOTNET_CMD" build "$REPO_ROOT/CobolToQuarkusMigration.csproj" --verbosity minimal; then
        echo -e "${GREEN}✅ Project builds successfully${NC}"
    else
        echo -e "${RED}❌ Project build failed${NC}"
        echo "Try running: dotnet restore CobolToQuarkusMigration.csproj"
        return 1
    fi

    # Check source folders
    echo ""
    echo "Checking source folders..."
    cobol_files=$(find "$REPO_ROOT/source" -name "*.cbl" 2>/dev/null | wc -l)
    copybook_files=$(find "$REPO_ROOT/source" \( -iname "*.cpy" -o -iname "*.dcl" \) 2>/dev/null | wc -l)
    total_files=$((cobol_files + copybook_files))
    
    if [ "$total_files" -gt 0 ]; then
        if [ "$cobol_files" -gt 0 ]; then
            echo -e "${GREEN}✅ Found $(printf "%8d" $cobol_files) COBOL files in source directory${NC}"
        fi
        if [ "$copybook_files" -gt 0 ]; then
            echo -e "${GREEN}✅ Found $(printf "%8d" $copybook_files) copybooks in source directory${NC}"
        fi
    else
        echo -e "${YELLOW}⚠️  No COBOL files or copybooks found in source directory${NC}"
        echo "   Add your COBOL files to ./source/ to test migration"
    fi

    # Check output directories
    echo ""
    echo "Checking output directories..."
    
    # Check Java output folder
    if [ -d "$REPO_ROOT/output/java" ]; then
        java_files=$(find "$REPO_ROOT/output/java" -name "*.java" 2>/dev/null | wc -l)
        if [ "$java_files" -gt 0 ]; then
            echo -e "${GREEN}✅ Found previous Java output ($java_files files) in output/java/${NC}"
        else
            echo -e "${BLUE}ℹ️  No previous Java output found in output/java/${NC}"
        fi
    else
        echo -e "${BLUE}ℹ️  Java output directory (output/java/) will be created during migration${NC}"
    fi
    
    # Check C# output folder
    if [ -d "$REPO_ROOT/output/csharp" ]; then
        csharp_files=$(find "$REPO_ROOT/output/csharp" -name "*.cs" 2>/dev/null | wc -l)
        if [ "$csharp_files" -gt 0 ]; then
            echo -e "${GREEN}✅ Found previous C# output ($csharp_files files) in output/csharp/${NC}"
        else
            echo -e "${BLUE}ℹ️  No previous C# output found in output/csharp/${NC}"
        fi
    else
        echo -e "${BLUE}ℹ️  C# output directory (output/csharp/) will be created during migration${NC}"
    fi
    
    # Check for reverse engineering output
    if [ -d "$REPO_ROOT/output" ]; then
        md_files=$(find "$REPO_ROOT/output" -name "*.md" 2>/dev/null | wc -l)
        if [ "$md_files" -gt 0 ]; then
            echo -e "${GREEN}✅ Found previous reverse engineering output ($md_files markdown files)${NC}"
        else
            echo -e "${BLUE}ℹ️  No previous reverse engineering output found${NC}"
        fi
    fi

    # Check logging infrastructure
    echo ""
    echo "Checking logging infrastructure..."
    if [ -d "$REPO_ROOT/Logs" ]; then
        log_files=$(find "$REPO_ROOT/Logs" -name "*.log" 2>/dev/null | wc -l)
        echo -e "${GREEN}✅ Log directory exists with $(printf "%8d" $log_files) log files${NC}"
    else
    mkdir -p "$REPO_ROOT/Logs"
        echo -e "${GREEN}✅ Created Logs directory${NC}"
    fi

    # Check for reverse engineering agents and models
    echo ""
    echo "Checking reverse engineering components..."
    re_components=0
    re_components_total=3
    
    [ -f "$REPO_ROOT/Models/BusinessLogic.cs" ] && ((re_components++))
    [ -f "$REPO_ROOT/Agents/BusinessLogicExtractorAgent.cs" ] && ((re_components++))
    [ -f "$REPO_ROOT/Processes/ReverseEngineeringProcess.cs" ] && ((re_components++))
    
    if [ $re_components -eq $re_components_total ]; then
        echo -e "${GREEN}✅ All reverse engineering components present ($re_components/$re_components_total)${NC}"
    elif [ $re_components -gt 0 ]; then
        echo -e "${YELLOW}⚠️  Partial reverse engineering support ($re_components/$re_components_total components)${NC}"
    else
        echo -e "${BLUE}ℹ️  Reverse engineering feature not installed${NC}"
    fi
    
    # Check for smart chunking infrastructure (v0.2)
    echo ""
    echo "Checking smart chunking infrastructure (v0.2)..."
    chunking_components=0
    chunking_total=3
    
    [ -f "$REPO_ROOT/Processes/SmartMigrationOrchestrator.cs" ] && ((chunking_components++))
    [ -f "$REPO_ROOT/Processes/ChunkedMigrationProcess.cs" ] && ((chunking_components++))
    [ -f "$REPO_ROOT/Processes/ChunkedReverseEngineeringProcess.cs" ] && ((chunking_components++))
    
    if [ $chunking_components -eq $chunking_total ]; then
        echo -e "${GREEN}✅ Smart chunking infrastructure complete ($chunking_components/$chunking_total)${NC}"
        echo -e "   ${CYAN}SmartMigrationOrchestrator${NC} - Routes files by size/complexity"
        echo -e "   ${CYAN}ChunkedMigrationProcess${NC} - Handles large file conversion"
        echo -e "   ${CYAN}ChunkedReverseEngineeringProcess${NC} - Handles large file RE analysis"
    elif [ $chunking_components -gt 0 ]; then
        echo -e "${YELLOW}⚠️  Partial smart chunking support ($chunking_components/$chunking_total components)${NC}"
    else
        echo -e "${YELLOW}⚠️  Smart chunking infrastructure not found${NC}"
    fi

    # Verify model deployments
    echo ""
    echo "Checking model deployments..."
    if load_configuration >/dev/null 2>&1 && load_ai_config >/dev/null 2>&1; then
        if [[ "${AZURE_OPENAI_SERVICE_TYPE}" == "GitHubCopilot" ]]; then
            echo -e "${GREEN}✅ Using GitHub Copilot SDK — no Azure deployment check needed${NC}"
            echo -e "  Model: ${AISETTINGS__MODELID:-not set}"
        else
            check_model_deployments
        fi
    else
        echo -e "${YELLOW}⚠️  Could not load config to verify deployments${NC}"
    fi

    echo ""
    echo -e "${GREEN}🚀 Ready to run migration!${NC}"
    echo ""
    echo "Migration Options:"
    echo "  Standard:         ./doctor.sh run"
    echo "  Reverse Engineer: ./doctor.sh reverse-eng"
    echo "  Conversion only:  ./doctor.sh convert-only"
    echo ""
    echo "Deterministic COBOL Analysis (Cobol-REKT):"
    echo "  Parse + ingest:   ./doctor.sh rekt-full"
    echo "  Parse only:       ./doctor.sh rekt-parse"
    echo "  Ingest existing:  ./doctor.sh rekt-ingest"
    echo "  Check status:     ./doctor.sh rekt-status"
    echo ""
    if [ $re_components -eq $re_components_total ]; then
        echo "Reverse Engineering Available:"
        echo "  Extract business logic from COBOL before migration"
        echo "  Generate documentation in markdown format"
        echo "  Run: ./doctor.sh reverse-eng"
        echo ""
    fi
    if [ "$total_files" -gt 0 ]; then
        echo "Expected Results:"
        echo "  - Process $cobol_files COBOL files and $copybook_files copybooks"
        echo "  - Generate Java files to output/java/ OR C# files to output/csharp/"
        echo "  - Create dependency maps"
        echo "  - Generate migration reports"
        echo ""
        echo "Target Language:"
        echo "  - Select during migration (Java or C#)"
        echo "  - Large files auto-split into multiple output files"
    fi
}

# Function to select migration speed profile
# Sets environment variables that override the three-tier reasoning system
# in appsettings.json via Program.cs OverrideSettingsFromEnvironment().
select_speed_profile() {
    echo ""
    echo "Speed Profile"
    echo "======================================"
    echo "  Controls how much reasoning effort the AI model spends per file."
    echo "  Higher effort means better output quality but slower processing."
    echo ""
    echo "  1) TURBO"
    echo "     Lowest reasoning on ALL files, no exceptions. Speed comes from low"
    echo "     reasoning effort + parallel file conversion (4 workers). 65K token"
    echo "     ceiling. Designed for testing and smoke runs."
    echo ""
    echo "  2) FAST"
    echo "     Low reasoning on most files, medium only on the most complex ones."
    echo "     32K token ceiling, parallel conversion (3 workers). Good for quick"
    echo "     iterations and proof-of-concept runs."
    echo ""
    echo "  3) BALANCED (default)"
    echo "     Uses the three-tier content-aware reasoning system. Simple files get"
    echo "     low effort, complex files get high effort. 100K token ceiling,"
    echo "     parallel conversion (2 workers). Recommended for production."
    echo ""
    echo "  4) THOROUGH"
    echo "     Maximum reasoning on all files regardless of complexity. 100K token"
    echo "     ceiling, parallel conversion (2 workers). Best for critical codebases"
    echo "     where accuracy matters more than speed."
    echo ""
    read -p "Enter choice (1-4) [default: 3]: " speed_choice
    speed_choice=$(echo "$speed_choice" | tr -d '[:space:]')

    case "$speed_choice" in
        1)
            echo -e "${GREEN}Selected: TURBO${NC}"
            export AI_LOW_REASONING_EFFORT="${AI_LOW_REASONING_EFFORT:-low}"
            export AI_MEDIUM_REASONING_EFFORT="${AI_MEDIUM_REASONING_EFFORT:-low}"
            export AI_HIGH_REASONING_EFFORT="${AI_HIGH_REASONING_EFFORT:-low}"
            export AI_MAX_OUTPUT_TOKENS="${AI_MAX_OUTPUT_TOKENS:-65536}"
            export AI_MIN_OUTPUT_TOKENS="${AI_MIN_OUTPUT_TOKENS:-8192}"
            export AI_LOW_MULTIPLIER="${AI_LOW_MULTIPLIER:-1.0}"
            export AI_MEDIUM_MULTIPLIER="${AI_MEDIUM_MULTIPLIER:-1.0}"
            export AI_HIGH_MULTIPLIER="${AI_HIGH_MULTIPLIER:-1.5}"
            export AI_STAGGER_DELAY_MS="${AI_STAGGER_DELAY_MS:-200}"
            export AI_MAX_PARALLEL_CONVERSION="${AI_MAX_PARALLEL_CONVERSION:-4}"
            export AI_RATE_LIMIT_SAFETY_FACTOR="${AI_RATE_LIMIT_SAFETY_FACTOR:-0.85}"
            ;;
        2)
            echo -e "${GREEN}Selected: FAST${NC}"
            export AI_LOW_REASONING_EFFORT="${AI_LOW_REASONING_EFFORT:-low}"
            export AI_MEDIUM_REASONING_EFFORT="${AI_MEDIUM_REASONING_EFFORT:-low}"
            export AI_HIGH_REASONING_EFFORT="${AI_HIGH_REASONING_EFFORT:-medium}"
            export AI_MAX_OUTPUT_TOKENS="${AI_MAX_OUTPUT_TOKENS:-32768}"
            export AI_MIN_OUTPUT_TOKENS="${AI_MIN_OUTPUT_TOKENS:-16384}"
            export AI_LOW_MULTIPLIER="${AI_LOW_MULTIPLIER:-1.0}"
            export AI_MEDIUM_MULTIPLIER="${AI_MEDIUM_MULTIPLIER:-1.5}"
            export AI_HIGH_MULTIPLIER="${AI_HIGH_MULTIPLIER:-2.0}"
            export AI_STAGGER_DELAY_MS="${AI_STAGGER_DELAY_MS:-500}"
            export AI_MAX_PARALLEL_CONVERSION="${AI_MAX_PARALLEL_CONVERSION:-3}"
            ;;
        4)
            echo -e "${GREEN}Selected: THOROUGH${NC}"
            export AI_LOW_REASONING_EFFORT="${AI_LOW_REASONING_EFFORT:-medium}"
            export AI_MEDIUM_REASONING_EFFORT="${AI_MEDIUM_REASONING_EFFORT:-high}"
            export AI_HIGH_REASONING_EFFORT="${AI_HIGH_REASONING_EFFORT:-high}"
            export AI_MAX_OUTPUT_TOKENS="${AI_MAX_OUTPUT_TOKENS:-100000}"
            export AI_MIN_OUTPUT_TOKENS="${AI_MIN_OUTPUT_TOKENS:-32768}"
            export AI_LOW_MULTIPLIER="${AI_LOW_MULTIPLIER:-2.0}"
            export AI_MEDIUM_MULTIPLIER="${AI_MEDIUM_MULTIPLIER:-3.0}"
            export AI_HIGH_MULTIPLIER="${AI_HIGH_MULTIPLIER:-3.5}"
            export AI_STAGGER_DELAY_MS="${AI_STAGGER_DELAY_MS:-1500}"
            export AI_MAX_PARALLEL_CONVERSION="${AI_MAX_PARALLEL_CONVERSION:-2}"
            ;;
        3|"")
            echo -e "${GREEN}Selected: BALANCED (default)${NC}"
            # Multipliers intentionally not overridden — uses appsettings.json defaults
            # (1.5/2.5/3.5 with 100K max) for the full three-tier content-aware system.
            export AI_STAGGER_DELAY_MS="${AI_STAGGER_DELAY_MS:-1000}"
            export AI_MAX_PARALLEL_CONVERSION="${AI_MAX_PARALLEL_CONVERSION:-2}"
            ;;
        *)
            echo -e "${YELLOW}Invalid choice, using BALANCED${NC}"
            ;;
    esac
    echo ""
}

# Function to run migration
run_migration() {
    echo -e "${BLUE}🚀 COBOL Migration Tool${NC}"
    echo "=============================================="

    echo -e "${BLUE}Using dotnet CLI:${NC} $DOTNET_CMD"

    # Load configuration
    echo "🔧 Loading AI configuration..."
    if ! load_configuration; then
        echo -e "${RED}❌ Configuration loading failed. Please run: ./doctor.sh setup${NC}"
        return 1
    fi

    # Load and validate configuration
    if ! load_ai_config; then
        echo -e "${RED}❌ Configuration loading failed. Please check your ai-config.local.env file.${NC}"
        return 1
    fi

    # Pre-check: verify AI connectivity
    if ! check_ai_connectivity; then
        echo -e "${RED}❌ Please fix connection issues first.${NC}"
        return 1
    fi

    # Check for existing reverse engineering results
    local re_output_file="$REPO_ROOT/output/reverse-engineering-details.md"
    local has_re_report="no"
    if [ -f "$re_output_file" ]; then
        has_re_report="yes"
    fi

    echo ""
    echo "📋 What would you like to do?"
    echo "========================================"
    echo "  1) Full Migration (Analysis + Code Conversion)"
    echo "  2) Reverse Engineering Report Only (no code conversion)"
    if [[ "$has_re_report" == "yes" ]]; then
        echo "  3) Code Conversion Only (use existing RE report)"
    fi
    echo ""
    
    local max_choice=3
    # [[ "$has_re_report" == "yes" ]] && max_choice=3
    
    read -p "Enter choice (1-$max_choice) [default: 1]: " action_choice
    
    # Default to full migration
    if [[ -z "$action_choice" ]]; then
        action_choice="1"
    fi

    # Handle Reverse Engineering Only
    if [[ "$action_choice" == "2" ]]; then
        echo ""
        echo -e "${GREEN}✅ Selected: Reverse Engineering Report Only${NC}"
        echo ""
        run_reverse_engineering
        return $?
    fi

    # Handle Conversion Only (if RE report exists)
    if [[ "$action_choice" == "3" ]] && [[ "$has_re_report" == "yes" ]]; then
        echo ""
        echo -e "${GREEN}✅ Selected: Code Conversion Only (using existing RE report)${NC}"
        # Set flag to skip RE and continue to language selection
        local skip_reverse_eng="--skip-reverse-engineering"
    else
        local skip_reverse_eng=""
    fi

    select_conversion_target || return 1

    # ========================
    # QUALITY GATE: Verify TARGET_LANGUAGE is correctly set before proceeding
    # ========================
    echo ""
    echo -e "${CYAN}🔒 Quality Gate: Verifying language selection...${NC}"
    if [[ "$TARGET_LANGUAGE" != "Java" ]] && [[ "$TARGET_LANGUAGE" != "CSharp" ]]; then
        echo -e "${RED}❌ QUALITY GATE FAILED: TARGET_LANGUAGE='$TARGET_LANGUAGE' is invalid${NC}"
        echo -e "${RED}   Must be 'Java' or 'CSharp'. Aborting migration.${NC}"
        return 1
    fi
    
    # Double-check: Ask for confirmation if C# was selected (to prevent accidental Java)
    if [[ "$TARGET_LANGUAGE" == "CSharp" ]]; then
        echo -e "${BOLD}${GREEN}▶▶▶ CONFIRMED: Target Language = C# (.NET) ◀◀◀${NC}"
    else
        echo -e "${BOLD}${GREEN}▶▶▶ CONFIRMED: Target Language = Java (${JAVA_FRAMEWORK}) ◀◀◀${NC}"
    fi
    echo -e "${GREEN}✅ Quality Gate PASSED: TARGET_LANGUAGE='$TARGET_LANGUAGE'${NC}"
    echo ""

    # Select speed profile
    select_speed_profile

    echo -e "${CYAN}🧩 Smart Chunking: AUTO-ENABLED${NC}"
    echo "================================"
    echo "Large files (>150K chars or >3000 lines) will automatically"
    echo "be split into semantic chunks for optimal processing."
    echo ""
    
    # Launch portal in background for monitoring
    local db_path="$REPO_ROOT/Data/migration.db"
    launch_portal_background "$db_path"
    
    echo "🚀 Starting COBOL to ${TARGET_LANGUAGE} Migration..."
    echo "=============================================="

    if [[ -z "$skip_reverse_eng" ]]; then
        echo ""
        echo -e "${BLUE}ℹ️  Full migration will include reverse engineering + ${TARGET_LANGUAGE} conversion${NC}"
        echo ""
    fi

    # Run the application - smart chunking is auto-detected
    # Export TARGET_LANGUAGE and output folder so it's available to the dotnet process
    export TARGET_LANGUAGE
    export MIGRATION_DB_PATH="$REPO_ROOT/Data/migration.db"
    export_run_output_folder
    
    echo -e "${CYAN}🎯 Target: ${TARGET_LANGUAGE}${NC}"
    echo -e "${CYAN}💾 Database: $MIGRATION_DB_PATH${NC}"
    
    "$DOTNET_CMD" run -- --source "$(conversion_source_dir)" $skip_reverse_eng "${PROGRAM_ARGS[@]}"
    local migration_exit=$?

    if [[ $migration_exit -ne 0 ]]; then
        echo ""
        echo -e "${RED}❌ Migration process failed (exit code $migration_exit).${NC}"
        echo -e "${BLUE}ℹ️  Portal is running at ${PORTAL_URL:-http://localhost:$DEFAULT_MCP_PORT} for debugging${NC}"
        return $migration_exit
    fi

    print_jcl_job_summary "$(current_run_output_dir)"
    
    # Ask if user wants to generate a migration report
    echo ""
    echo -e "${BLUE}📄 Generate Migration Report?${NC}"
    echo "========================================"
    read -p "Generate a detailed migration report for this run? (Y/n): " -r
    echo ""
    if [[ $REPLY =~ ^[Yy]$ ]] || [[ -z $REPLY ]]; then
        generate_migration_report
    fi

    echo ""
    echo -e "${GREEN}✅ Migration completed successfully!${NC}"
    echo -e "${BLUE}🌐 Portal is running at ${PORTAL_URL:-http://localhost:$DEFAULT_MCP_PORT}${NC}"
    echo -e "${CYAN}📊 View results in 'Migration Monitor' or '📄 Reverse Engineering Results'${NC}"
    echo ""
    if [[ -n "$PORTAL_PID" ]] && kill -0 "$PORTAL_PID" 2>/dev/null; then
        echo -e "${YELLOW}Press Ctrl+C to stop the portal when done viewing.${NC}"
        # Bring portal to foreground by waiting for it
        wait "$PORTAL_PID"
    fi
}

# Function to resume migration
run_resume() {
    echo -e "${BLUE}🔄 Resuming COBOL to Java Migration...${NC}"
    echo "======================================"

    echo -e "${BLUE}Using dotnet CLI:${NC} $DOTNET_CMD"

    # Load configuration
    if ! load_configuration || ! load_ai_config; then
        echo -e "${RED}❌ Configuration loading failed. Please check your setup.${NC}"
        return 1
    fi

    echo ""
    echo "Checking for resumable migration state..."
    
    # Check for existing partial results
    if [ -d "$REPO_ROOT/output" ] && [ "$(ls -A $REPO_ROOT/output 2>/dev/null)" ]; then
        echo -e "${GREEN}✅ Found existing migration output${NC}"
        echo "Resuming from last position..."
    else
        echo -e "${YELLOW}⚠️  No previous migration state found${NC}"
        echo "Starting fresh migration..."
    fi

    # Run with resume logic
    export MIGRATION_DB_PATH="$REPO_ROOT/Data/migration.db"
    "$DOTNET_CMD" run -- --source "$(conversion_source_dir)" --resume "${PROGRAM_ARGS[@]}"
}

# Function to monitor migration
run_monitor() {
    echo -e "${BLUE}📊 Migration Progress Monitor${NC}"
    echo "============================"

    if [ ! -d "$REPO_ROOT/Logs" ]; then
        echo -e "${YELLOW}⚠️  No logs directory found${NC}"
        return 1
    fi

    echo "Monitoring migration logs..."
    echo "Press Ctrl+C to exit monitoring"
    echo ""

    # Monitor log files for progress
    tail -f "$REPO_ROOT/Logs"/*.log 2>/dev/null || echo "No active log files found"
}

# Function to validate system
run_validate() {
    echo -e "${BLUE}✅ System Validation${NC}"
    echo "==================="

    errors=0

    # Check .NET
    if command -v dotnet >/dev/null 2>&1; then
        echo -e "${GREEN}✅ .NET CLI available${NC}"
    else
        echo -e "${RED}❌ .NET CLI not found${NC}"
        ((errors++))
    fi

    # Check configuration files
    required_files=(
        "Config/ai-config.env.example"
        "Config/load-config.sh"
        "Config/appsettings.json"
        "CobolToQuarkusMigration.csproj"
        "Program.cs"
    )

    for file in "${required_files[@]}"; do
    if [ -f "$REPO_ROOT/$file" ]; then
            echo -e "${GREEN}✅ $file${NC}"
        else
            echo -e "${RED}❌ Missing: $file${NC}"
            ((errors++))
        fi
    done

    # Check directories
    for dir in "source" "output"; do
    if [ -d "$REPO_ROOT/$dir" ]; then
            echo -e "${GREEN}✅ Directory: $dir${NC}"
        else
            echo -e "${YELLOW}⚠️  Creating directory: $dir${NC}"
            mkdir -p "$REPO_ROOT/$dir"
        fi
    done

    # Validate reverse engineering components
    echo ""
    echo "Checking reverse engineering feature..."
    re_valid=0
    [ -f "$REPO_ROOT/Models/BusinessLogic.cs" ] && ((re_valid++))
    [ -f "$REPO_ROOT/Agents/BusinessLogicExtractorAgent.cs" ] && ((re_valid++))
    [ -f "$REPO_ROOT/Processes/ReverseEngineeringProcess.cs" ] && ((re_valid++))
    
    if [ $re_valid -eq 3 ]; then
        echo -e "${GREEN}✅ Reverse engineering feature: Complete (3/3 components)${NC}"
    elif [ $re_valid -gt 0 ]; then
        echo -e "${YELLOW}⚠️  Reverse engineering feature: Incomplete ($re_valid/3 components)${NC}"
        ((errors++))
    else
        echo -e "${BLUE}ℹ️  Reverse engineering feature: Not installed (optional)${NC}"
    fi
    
    # Validate smart chunking infrastructure (v0.2)
    echo ""
    echo "Checking smart chunking infrastructure (v0.2)..."
    chunk_valid=0
    [ -f "$REPO_ROOT/Processes/SmartMigrationOrchestrator.cs" ] && ((chunk_valid++))
    [ -f "$REPO_ROOT/Processes/ChunkedMigrationProcess.cs" ] && ((chunk_valid++))
    [ -f "$REPO_ROOT/Processes/ChunkedReverseEngineeringProcess.cs" ] && ((chunk_valid++))
    [ -f "$REPO_ROOT/Chunking/ChunkingOrchestrator.cs" ] && ((chunk_valid++))
    
    if [ $chunk_valid -eq 4 ]; then
        echo -e "${GREEN}✅ Smart chunking infrastructure: Complete (4/4 components)${NC}"
    elif [ $chunk_valid -gt 0 ]; then
        echo -e "${YELLOW}⚠️  Smart chunking infrastructure: Incomplete ($chunk_valid/4 components)${NC}"
    else
        echo -e "${YELLOW}⚠️  Smart chunking infrastructure: Not found${NC}"
    fi

    if [ $errors -eq 0 ]; then
        echo -e "${GREEN}🎉 System validation passed!${NC}"
        return 0
    else
        echo -e "${RED}❌ System validation failed with $errors errors${NC}"
        return 1
    fi
}

# Function for conversation log generation
run_conversation() {
    echo -e "${BLUE}💭 Conversation Log Generator${NC}"
    echo "=============================="

    echo -e "${BLUE}Using dotnet CLI:${NC} $DOTNET_CMD"
    
    # Load configuration
    if ! load_configuration || ! load_ai_config; then
        echo -e "${RED}❌ Configuration loading failed.${NC}"
        return 1
    fi

    echo "Generating readable conversation log from migration data..."
    echo ""

    export MIGRATION_DB_PATH="$REPO_ROOT/Data/migration.db"
    "$DOTNET_CMD" run -- conversation
}

# Function for reverse engineering
run_reverse_engineering() {
    echo -e "${BLUE}🔍 Running Reverse Engineering Analysis${NC}"
    echo "========================================"

    echo -e "${BLUE}Using dotnet CLI:${NC} $DOTNET_CMD"

    # Load configuration
    echo "🔧 Loading AI configuration..."
    if ! load_configuration; then
        echo -e "${RED}❌ Configuration loading failed. Please run: ./doctor.sh setup${NC}"
        return 1
    fi

    # Load and validate configuration
    if ! load_ai_config; then
        echo -e "${RED}❌ Configuration loading failed. Please check your ai-config.local.env file.${NC}"
        return 1
    fi

    # Pre-check: verify AI connectivity
    if ! check_ai_connectivity; then
        echo -e "${RED}❌ Please fix connection issues first.${NC}"
        return 1
    fi

    # Check if reverse engineering components are present
    if [ ! -f "$REPO_ROOT/Processes/ReverseEngineeringProcess.cs" ]; then
        echo -e "${RED}❌ Reverse engineering feature not found.${NC}"
        echo "This feature may not be available in your version."
        return 1
    fi

    # Select speed profile
    select_speed_profile

    echo ""
    echo "🔍 Starting Reverse Engineering Analysis..."
    echo "=========================================="
    echo ""
    echo "This will:"
    echo "  • Extract business logic as feature descriptions and use cases"
    echo "  • Analyze modernization opportunities"
    echo "  • Generate markdown documentation"
    echo ""

    # Check for COBOL files
    cobol_count=$(find "$REPO_ROOT/source" -name "*.cbl" 2>/dev/null | wc -l)
    copybook_count=$(find "$REPO_ROOT/source" \( -iname "*.cpy" -o -iname "*.dcl" \) 2>/dev/null | wc -l)
    total_count=$((cobol_count + copybook_count))
    
    if [ "$total_count" -eq 0 ]; then
        echo -e "${YELLOW}⚠️  No COBOL files or copybooks found in ./source/${NC}"
        echo "Add COBOL files to analyze and try again."
        return 1
    fi

    if [ "$cobol_count" -gt 0 ]; then
        echo -e "Found ${GREEN}$cobol_count${NC} COBOL file(s) to analyze"
    fi
    if [ "$copybook_count" -gt 0 ]; then
        echo -e "Found ${GREEN}$copybook_count${NC} copybook(s) to analyze"
    fi
    echo ""

    # Show file size info
    local total_lines=0
    local large_file_count=0
    if command -v wc >/dev/null 2>&1; then
        total_lines=$(find "$REPO_ROOT/source" -name "*.cbl" -exec wc -l {} + 2>/dev/null | tail -1 | awk '{print $1}')
        # Count files over threshold
        while IFS= read -r file; do
            local lines=$(wc -l < "$file" 2>/dev/null | tr -d ' ')
            if [[ "$lines" -gt 3000 ]]; then
                large_file_count=$((large_file_count + 1))
            fi
        done < <(find "$REPO_ROOT/source" -name "*.cbl" 2>/dev/null)
        
        if [[ "$large_file_count" -gt 0 ]]; then
            echo -e "${CYAN}🧩 Smart Chunking: AUTO-ENABLED${NC}"
            echo "   Large files detected: $large_file_count file(s) over threshold"
            echo "   Files >150K chars or >3000 lines will use ChunkedReverseEngineeringProcess"
            echo "   Semantic boundary detection preserves paragraph/section context"
            echo ""
        fi
    fi

    # Launch portal in background for monitoring
    launch_portal_background

    # Run the reverse engineering command - chunking is auto-detected
    export MIGRATION_DB_PATH="$REPO_ROOT/Data/migration.db"
    "$DOTNET_CMD" run reverse-engineer --source "$(conversion_source_dir)" "${PROGRAM_ARGS[@]}"

    local exit_code=$?

    if [ $exit_code -eq 0 ]; then
        echo ""
        echo -e "${GREEN}✅ Reverse engineering completed successfully!${NC}"
        echo ""
        echo "Output files created in: ./output/"
        echo "  • reverse-engineering-details.md - Complete analysis with business logic and technical details"
        echo "  • Results persisted to database — use './doctor.sh convert-only' and answer 'y' to"
        echo "    inject them into conversion prompts (or pass --skip-reverse-engineering --reuse-re)"
        echo ""
        echo -e "${CYAN}📄 View in Portal:${NC}"
        echo "  • Portal running at: ${PORTAL_URL:-http://localhost:${DEFAULT_MCP_PORT}}"
        echo "  • Click '📄 Reverse Engineering Results' button to view the full RE report"
        echo "  • Each run card now has a '🔬 RE Results' button to view or delete persisted results"
        echo ""
        echo "Next steps:"
        echo "  • Review the generated documentation in portal or output folder"
        echo "  • Run full migration: ./doctor.sh run"
        echo "  • Or run conversion only with RE context: ./doctor.sh convert-only  (answer 'y' to reuse)"
        echo ""
        if [ -n "$PORTAL_PID" ]; then
            echo -e "${CYAN}Portal is running. Press Ctrl+C to stop.${NC}"
            wait $PORTAL_PID 2>/dev/null
        fi
    else
        echo ""
        echo -e "${RED}❌ Reverse engineering failed (exit code $exit_code)${NC}"
        if [ -n "$PORTAL_PID" ] || [ "${PORTAL_REUSED:-0}" = "1" ]; then
            echo -e "${YELLOW}Portal is still running at ${PORTAL_URL:-http://localhost:${DEFAULT_MCP_PORT}} for debugging${NC}"
        fi
    fi

    return $exit_code
}

select_conversion_target() {
    if [[ -z "${TARGET_LANGUAGE:-}" ]]; then
        echo ""
        echo "Select Target Language"
        echo "======================"
        echo "  1) Java (Quarkus)"
        echo "  2) C# (.NET)"
        echo "  3) Java (Spring Boot)"
        local lang_choice
        read -p "Enter choice (1-3) [default: 1]: " -r lang_choice
        lang_choice="$(echo "$lang_choice" | tr -d '[:space:]')"
        case "$lang_choice" in
            ""|1) export TARGET_LANGUAGE="Java" JAVA_FRAMEWORK="Quarkus" ;;
            2) export TARGET_LANGUAGE="CSharp" ;;
            3) export TARGET_LANGUAGE="Java" JAVA_FRAMEWORK="Spring" ;;
            *) echo "Invalid target choice: $lang_choice" >&2; return 1 ;;
        esac
    fi
    case "$TARGET_LANGUAGE" in
        Java)
            case "${JAVA_FRAMEWORK:-Quarkus}" in
                Spring|Quarkus) export JAVA_FRAMEWORK="${JAVA_FRAMEWORK:-Quarkus}" ;;
                *) echo "Invalid Java framework: $JAVA_FRAMEWORK (use Spring or Quarkus)" >&2; return 1 ;;
            esac
            echo "Selected target: Java ($JAVA_FRAMEWORK)"
            ;;
        CSharp) echo "Selected target: C# (.NET)" ;;
        *) echo "Invalid target language: $TARGET_LANGUAGE" >&2; return 1 ;;
    esac
}

# Function to run conversion-only (skip reverse engineering)
run_conversion_only() {
    echo -e "${BLUE}🔄 Starting COBOL to Java Conversion (Skip Reverse Engineering)${NC}"
    echo "================================================================"

    echo -e "${BLUE}Using dotnet CLI:${NC} $DOTNET_CMD"

    # Load configuration
    echo "🔧 Loading AI configuration..."
    if ! load_configuration; then
        echo -e "${RED}❌ Configuration loading failed. Please run: ./doctor.sh setup${NC}"
        return 1
    fi

    # Load and validate configuration
    if ! load_ai_config; then
        echo -e "${RED}❌ Configuration loading failed. Please check your ai-config.local.env file.${NC}"
        return 1
    fi

    # Pre-check: verify AI connectivity
    if ! check_ai_connectivity; then
        echo -e "${RED}❌ Please fix connection issues first.${NC}"
        return 1
    fi

    # Select speed profile
    select_speed_profile

    echo ""
    echo "🔄 Starting Conversion Only..."
    echo "=============================="
    echo ""
    echo -e "${BLUE}ℹ️  Reverse engineering will be skipped${NC}"
    echo ""

    # ------------------------------------------------------------------
    # BUSINESS LOGIC REUSE PROMPT
    # ------------------------------------------------------------------
    echo -e "${BOLD}♻️  Reuse Business Logic from a Previous RE Run?${NC}"
    echo "============================================================"
    echo "  If you ran reverse engineering on this source before, its business"
    echo "  logic can be injected into the conversion prompts. Off by default:"
    echo "  in testing it made the converters follow the summary and drop"
    echo "  COBOL paths such as error and abend handling."
    echo ""
    read -p "Reuse business logic from last RE run? (y/N): " -r
    echo ""
    local reuse_re_flag=""
    if [[ $REPLY =~ ^[Yy]$ ]]; then
        reuse_re_flag="--reuse-re"
        echo -e "${GREEN}✅ Will load business logic from previous RE run and inject into prompts${NC}"
    else
        echo -e "${BLUE}ℹ️  Pure conversion mode — no business logic context will be used${NC}"
    fi
    echo ""

    select_conversion_target || return 1
    # Export output folder variables based on language selection
    export_run_output_folder

    # Run the application with skip-reverse-engineering flag
    export MIGRATION_DB_PATH="$REPO_ROOT/Data/migration.db"
    
    # Check for resume flag
    resume_flag=""
    if [[ "$1" == "--resume" ]]; then
        resume_flag="--resume"
    fi
    
    "$DOTNET_CMD" run -- --source "$(conversion_source_dir)" --skip-reverse-engineering $reuse_re_flag $resume_flag "${PROGRAM_ARGS[@]}"
    local migration_exit=$?

    if [[ $migration_exit -ne 0 ]]; then
        echo ""
        echo -e "${RED}❌ Conversion process failed (exit code $migration_exit). Skipping MCP web UI launch.${NC}"
        return $migration_exit
    fi

    print_jcl_job_summary "$(current_run_output_dir)"

    local db_path
    if ! db_path="$(get_migration_db_path)" || [[ -z "$db_path" ]]; then
        echo ""
        echo -e "${YELLOW}⚠️  Could not resolve migration database path. MCP web UI will not be started automatically.${NC}"
        return 0
    fi

    if [[ "${MCP_AUTO_LAUNCH:-1}" != "1" ]]; then
        echo ""
        echo -e "${BLUE}ℹ️  MCP web UI launch skipped (MCP_AUTO_LAUNCH set to ${MCP_AUTO_LAUNCH}).${NC}"
        echo -e "Use ${BOLD}MIGRATION_DB_PATH=$db_path MCP_WEB_PORT=$DEFAULT_MCP_PORT $DOTNET_CMD run --project \"$REPO_ROOT/McpChatWeb\"${NC} to start manually."
        return 0
    fi

    launch_mcp_web_ui "$db_path"
}

# Cobol-REKT Integration

# Container names and host ports come from the environment, then Config/ai-config.local.env,
# then these defaults, so two checkouts on one machine can run side by side. They are
# exported because docker-compose.yml reads the same variables.
resolve_runtime_setting() {
    local key="$1" default="$2" value="${!1:-}"
    [[ -n "$value" ]] || value="$(read_local_config_value "$key")"
    printf '%s' "${value:-$default}"
}
NEO4J_CONTAINER="$(resolve_runtime_setting NEO4J_CONTAINER cobol-migration-neo4j)"
NEO4J_HTTP_PORT="$(resolve_runtime_setting NEO4J_HTTP_PORT 7474)"
NEO4J_BOLT_PORT="$(resolve_runtime_setting NEO4J_BOLT_PORT 7687)"
PORTAL_CONTAINER="$(resolve_runtime_setting PORTAL_CONTAINER cobol-migration-portal)"
REKT_GENERATED_COPYBOOK_DIRS="$(resolve_runtime_setting REKT_GENERATED_COPYBOOK_DIRS copy-generated)"
# rekt-parse runs Starforge, the in-process .NET parser. The Java REKT parser was removed;
# PARSER_ENGINE=rekt or both is still accepted and parses with Starforge.
PARSER_ENGINE="$(resolve_runtime_setting PARSER_ENGINE starforge)"
# Platform contracts and dependency profiles shipped with the repository.
REKT_CONTRACTS_DIR="$REPO_ROOT/contracts"
export NEO4J_CONTAINER NEO4J_HTTP_PORT NEO4J_BOLT_PORT PORTAL_CONTAINER \
    REKT_GENERATED_COPYBOOK_DIRS REKT_CONTRACTS_DIR PARSER_ENGINE
# Optional dependency inputs preserve an explicitly empty shell override.
if [[ "${REKT_CICS_RESOURCE_DEFINITIONS+x}" != x ]]; then
    configured_resources="$(read_local_config_value REKT_CICS_RESOURCE_DEFINITIONS)"
    [[ -z "$configured_resources" ]] || export REKT_CICS_RESOURCE_DEFINITIONS="$configured_resources"
fi
if [[ "${REKT_DEPENDENCY_PROFILE+x}" != x ]]; then
    configured_profile="$(read_local_config_value REKT_DEPENDENCY_PROFILE)"
    # The documented IBM runtime services (Language Environment, IMS, Db2) are on by default.
    [[ -n "$configured_profile" || ! -f "$REKT_CONTRACTS_DIR/ibm-platform-services-v1.json" ]] \
        || configured_profile="$REKT_CONTRACTS_DIR/ibm-platform-services-v1.json"
    [[ -z "$configured_profile" ]] || export REKT_DEPENDENCY_PROFILE="$configured_profile"
fi
[[ "${REKT_DEPENDENCY_PROFILE:-}" != none ]] || export REKT_DEPENDENCY_PROFILE=""
if [[ "${REKT_PLATFORM_CONTRACTS+x}" != x ]]; then
    configured_platform="$(read_local_config_value REKT_PLATFORM_CONTRACTS)"
    # IBM screen-key (DFHAID) and BMS attribute (DFHBMSCA) meanings are on by default.
    [[ -n "$configured_platform" || ! -f "$REKT_CONTRACTS_DIR/cics-terminal-and-bms-v1.json" ]] \
        || configured_platform="$REKT_CONTRACTS_DIR/cics-terminal-and-bms-v1.json"
    [[ -z "$configured_platform" ]] || export REKT_PLATFORM_CONTRACTS="$configured_platform"
fi
# "none" switches the built-in platform contracts off.
[[ "${REKT_PLATFORM_CONTRACTS:-}" != none ]] || export REKT_PLATFORM_CONTRACTS=""
if [[ "${REKT_SQL_DECLARATIONS+x}" != x ]]; then
    configured_sql="$(read_local_config_value REKT_SQL_DECLARATIONS)"
    [[ -z "$configured_sql" ]] || export REKT_SQL_DECLARATIONS="$configured_sql"
fi
# Unset means: find each estate's own Db2 declarations (rekt_sql_declarations_for).
# A moved port is passed on to the CLI and portal; otherwise their own settings apply unchanged.
if [[ "$NEO4J_BOLT_PORT" != "7687" && -z "${ApplicationSettings__Neo4j__Uri:-}" ]]; then
    export ApplicationSettings__Neo4j__Uri="bolt://localhost:$NEO4J_BOLT_PORT"
fi
compose_project_name() {
    local name="${COMPOSE_PROJECT_NAME:-$(basename "$REPO_ROOT")}"
    printf '%s' "$name" | tr '[:upper:]' '[:lower:]' | tr -cd 'a-z0-9_-'
}

# A wrong password is invisible from outside: each container's healthcheck uses the credential
# baked into it at creation and stays healthy, while the run only warns that the graph is
# skipped. Another checkout on the same machine can also hold the default names and ports.
check_neo4j_graphs() {
    command -v docker >/dev/null 2>&1 || return 0
    docker info >/dev/null 2>&1 || return 0

    echo
    echo -e "${BLUE}🔍 Checking Neo4j graphs...${NC}"
    local project entry name key port state owner password holder problems=0
    project="$(compose_project_name)"
    for entry in "$NEO4J_CONTAINER:NEO4J_PASSWORD:$NEO4J_BOLT_PORT"; do
        IFS=: read -r name key port <<<"$entry"

        holder=$(docker ps --filter "publish=$port" --format '{{.Names}}' 2>/dev/null | grep -vx "$name" | head -1)
        if [[ -n "$holder" ]]; then
            echo -e "  ${RED}❌ Port $port (for $name) is already published by $holder${NC}"
            problems=$((problems + 1))
        fi

        if ! state=$(docker inspect --format '{{.State.Status}}' "$name" 2>/dev/null); then
            echo -e "  ${BLUE}ℹ️  $name: not created yet${NC}"
            continue
        fi
        owner=$(docker inspect --format '{{index .Config.Labels "com.docker.compose.project"}}' "$name" 2>/dev/null)
        if [[ -n "$owner" && "$owner" != "$project" ]]; then
            echo -e "  ${RED}❌ $name belongs to another checkout (compose project '$owner')${NC}"
            problems=$((problems + 1))
            continue
        fi
        if [[ "$state" != "running" ]]; then
            echo -e "  ${BLUE}ℹ️  $name: $state${NC}"
            continue
        fi

        password="$(read_local_config_value "$key")"
        if container_exec "$name" cypher-shell -u neo4j -p "$password" "RETURN 1" >/dev/null 2>&1; then
            echo -e "  ${GREEN}✅ $name: $key authenticates${NC}"
        else
            echo -e "  ${RED}❌ $name: $key in Config/ai-config.local.env does not authenticate${NC}"
            echo "     The password was fixed when its data volume was first created. Set that value,"
            echo "     or remove the container and its volume to re-initialise the graph."
            problems=$((problems + 1))
        fi
    done

    if (( problems > 0 )); then
        echo
        echo "  To run beside another checkout, give this one its own names and ports in"
        echo "  Config/ai-config.local.env (see 'Containers and ports' in Config/ai-config.env.example):"
        echo "    NEO4J_CONTAINER, NEO4J_HTTP_PORT, NEO4J_BOLT_PORT"
    fi

    check_single_graph_migration || problems=$((problems + 1))
    (( problems == 0 ))
}

# The migration and REKT graphs used to live in two instances. Their settings are ignored now,
# and their volumes still hold the old data, so both are pointed out once rather than
# silently kept or deleted.
check_single_graph_migration() {
    local obsolete=() key volume project leftover=()
    for key in REKT_NEO4J_PASSWORD REKT_NEO4J_CONTAINER REKT_NEO4J_HTTP_PORT REKT_NEO4J_BOLT_PORT REKT_NEO4J_URI; do
        [[ -n "$(read_local_config_value "$key")" || -n "$(printenv "$key")" ]] && obsolete+=("$key")
    done
    project="$(compose_project_name)"
    for volume in neo4j_data neo4j_logs neo4j_import rekt_neo4j_data rekt_neo4j_logs rekt_neo4j_import; do
        docker volume inspect "${project}_${volume}" >/dev/null 2>&1 && leftover+=("${project}_${volume}")
    done
    (( ${#obsolete[@]} + ${#leftover[@]} > 0 )) || return 0

    echo
    echo -e "  ${YELLOW}ℹ️  The migration and REKT graphs now share one Neo4j ($NEO4J_CONTAINER).${NC}"
    if (( ${#obsolete[@]} > 0 )); then
        echo "     No longer used; remove from Config/ai-config.local.env: ${obsolete[*]}"
    fi
    if (( ${#leftover[@]} > 0 )); then
        echo "     Volumes from the two earlier instances can be removed once ./doctor.sh rekt-ingest"
        echo "     has filled the new graph:"
        echo "       docker volume rm ${leftover[*]}"
    fi
    (( ${#obsolete[@]} == 0 ))
}

# Compose commands take service names, which stay fixed while container names vary.
NEO4J_SERVICE="neo4j"

# Current Docker ships Compose as a plugin; older installs only have the standalone binary.
# docker exec with container-side paths (/app, /source, /output). Git Bash rewrites any
# argument that looks like a POSIX path into a Windows one (/source -> C:/Program Files/Git/source),
# so path conversion is switched off for these calls only; host paths elsewhere still need it.
container_exec() {
    MSYS_NO_PATHCONV=1 MSYS2_ARG_CONV_EXCL='*' docker exec "$@"
}

run_compose() {
    # Bind-mounted reports must be owned by the host user for relocation and cleanup.
    local REKT_UID="${REKT_UID:-$(id -u)}" REKT_GID="${REKT_GID:-$(id -g)}"
    export REKT_UID REKT_GID

    # Docker creates missing bind sources as root regardless of the container's user.
    if ! mkdir -p "$REPO_ROOT/output/rekt"; then
        echo "Cannot prepare REKT output directory. Check ownership and permissions: $REPO_ROOT/output/rekt" >&2
        return 1
    fi

    if docker compose version >/dev/null 2>&1; then
        docker compose -f "$REPO_ROOT/docker-compose.yml" "$@"
    else
        docker-compose -f "$REPO_ROOT/docker-compose.yml" "$@"
    fi
}
# Historical placeholder marker; absence of this marker does not attest authenticity.
REKT_STUB_MARKER="AUTO-GENERATED STUB COPYBOOK"
NEO4J_IMAGE="neo4j:5.15.0"

# Match the Docker daemon API instead of forcing a client version.
detect_docker_api_version() {
    local server_api
    server_api=$(
        unset DOCKER_API_VERSION
        docker version --format '{{.Server.APIVersion}}' 2>/dev/null
    )

    if [[ -n "$server_api" ]]; then
        export DOCKER_API_VERSION="$server_api"
    else
        unset DOCKER_API_VERSION
    fi
}

ensure_neo4j_image() {
    detect_docker_api_version

    if ! command -v docker >/dev/null 2>&1; then
        echo -e "${RED}❌ Docker is required to install the Neo4j image.${NC}"
        return 1
    fi

    if docker image inspect "$NEO4J_IMAGE" >/dev/null 2>&1; then
        echo -e "${GREEN}✅ Neo4j image is available: $NEO4J_IMAGE${NC}"
        return 0
    fi

    echo -e "${BLUE}📦 Pulling Neo4j image: $NEO4J_IMAGE${NC}"
    local pull_output
    if ! pull_output=$(docker pull "$NEO4J_IMAGE" 2>&1); then
        echo -e "${RED}❌ Failed to pull Neo4j image:${NC}"
        printf '%s\n' "$pull_output" | sed 's/^/  /'
        echo ""
        echo -e "${YELLOW}Retry with:${NC}"
        echo "  docker pull $NEO4J_IMAGE"
        return 1
    fi

    echo -e "${GREEN}✅ Neo4j image downloaded: $NEO4J_IMAGE${NC}"
}

# Resolves the CLI assembly once so per-program checks launch it directly: dotnet run
# re-evaluates the project on every call, which a large estate multiplies.
ensure_lma_cli() {
    [[ -n "${_LMA_CLI_ASSEMBLY:-}" ]] && return 0
    local assembly="${MIGRATION_CLI_ASSEMBLY:-}"
    # An explicit prebuilt assembly is used as is; building from source would replace it.
    if [[ -z "$assembly" ]]; then
        if ! (cd "$REPO_ROOT" && "$DOTNET_CMD" build CobolToQuarkusMigration.csproj -v q -nologo >/dev/null 2>&1); then
            echo -e "${RED}❌ Build failed. Run: dotnet build CobolToQuarkusMigration.csproj${NC}" >&2
            return 1
        fi
        assembly="$(cd "$REPO_ROOT" && "$DOTNET_CMD" build CobolToQuarkusMigration.csproj -nologo -getProperty:TargetPath 2>/dev/null)"
    fi
    if [[ ! -f "$assembly" ]]; then
        echo -e "${RED}❌ Migration CLI assembly not found: ${assembly:-unresolved}${NC}" >&2
        return 1
    fi
    export _LMA_CLI_ASSEMBLY="$assembly"
}

lma_cli() {
    [[ -n "${_LMA_CLI_ASSEMBLY:-}" ]] || ensure_lma_cli || return 1
    lma_cli_run "$_LMA_CLI_ASSEMBLY" "$@"
}

validate_parser_engine() {
    case "$PARSER_ENGINE" in
        starforge) return 0 ;;
        rekt|both)
            echo -e "${YELLOW}ℹ️  PARSER_ENGINE=$PARSER_ENGINE: the Java REKT parser was removed; parsing with Starforge.${NC}"
            PARSER_ENGINE=starforge
            return 0 ;;
    esac
    echo -e "${RED}❌ PARSER_ENGINE must be starforge (got '$PARSER_ENGINE').${NC}" >&2
    return 1
}

# Like ensure_lma_cli; STARFORGE_CLI_ASSEMBLY selects a prebuilt parser instead of a Release build.
ensure_starforge_cli() {
    [[ -n "${_STARFORGE_CLI_ASSEMBLY:-}" ]] && return 0
    local assembly="${STARFORGE_CLI_ASSEMBLY:-}"
    local project="$REPO_ROOT/Parser/Starforge.Cobol.Cli/Starforge.Cobol.Cli.csproj"
    if [[ -z "$assembly" ]]; then
        if ! "$DOTNET_CMD" build "$project" -c Release -v q -nologo >/dev/null 2>&1; then
            echo -e "${RED}❌ Build failed. Run: dotnet build Parser/Starforge.Cobol.Cli -c Release${NC}" >&2
            return 1
        fi
        assembly="$("$DOTNET_CMD" build "$project" -c Release -nologo -getProperty:TargetPath 2>/dev/null | tr -d '\r')"
    fi
    if [[ ! -f "$assembly" ]]; then
        echo -e "${RED}❌ Starforge parser assembly not found: ${assembly:-unresolved}${NC}" >&2
        return 1
    fi
    export _STARFORGE_CLI_ASSEMBLY="$assembly"
}

starforge_cli() {
    [[ -n "${_STARFORGE_CLI_ASSEMBLY:-}" ]] || ensure_starforge_cli || return 1
    lma_cli_run "$_STARFORGE_CLI_ASSEMBLY" "$@"
}

# Site rules taught with ./doctor.sh teach-parser. The local file stays git-ignored; shared generic
# rules live in contracts/starforge-dialect.json. STARFORGE_RULES / STARFORGE_SHARED_RULES override paths.
starforge_rules_file() {
    printf '%s\n' "${STARFORGE_RULES:-$REPO_ROOT/Config/starforge-dialect.local.json}"
}

starforge_shared_rules_file() {
    if [[ -n "${STARFORGE_SHARED_RULES:-}" ]]; then
        [[ "$STARFORGE_SHARED_RULES" == none ]] || printf '%s\n' "$STARFORGE_SHARED_RULES"
        return 0
    fi
    [[ -z "${STARFORGE_RULES:-}" ]] && printf '%s\n' "$REPO_ROOT/contracts/starforge-dialect.json"
    return 0
}

# Sets _STARFORGE_RULES_ARGS to repeatable "--rules <file>" flags (shared first, local overriding).
# Skips an unmodified empty shared rules file so zero-rule estates do not report active taught rules.
starforge_rules_args() {
    local shared rules compact
    shared="$(starforge_shared_rules_file)"
    rules="$(starforge_rules_file)"
    _STARFORGE_RULES_ARGS=()
    if [[ -n "$shared" && -f "$shared" ]]; then
        compact="$(tr -d '[:space:]' < "$shared" 2>/dev/null || true)"
        [[ "$compact" == '{"version":1,"rules":[]}' ]] || _STARFORGE_RULES_ARGS+=(--rules "$shared")
    fi
    [[ -n "$rules" && -f "$rules" ]] && _STARFORGE_RULES_ARGS+=(--rules "$rules")
    return 0
}

# Random version-4 UUID as 32 lowercase hex digits. Git Bash for Windows may lack
# both /proc/sys/kernel/random/uuid and uuidgen, so /dev/urandom is the fallback.
new_run_identity() {
    local id=""
    if [[ -r /proc/sys/kernel/random/uuid ]]; then
        id=$(cat /proc/sys/kernel/random/uuid 2>/dev/null)
    elif command -v uuidgen >/dev/null 2>&1; then
        id=$(uuidgen 2>/dev/null)
    fi
    id=$(printf '%s' "$id" | tr -d '-' | tr 'A-F' 'a-f')
    if [[ ! "$id" =~ ^[0-9a-f]{32}$ ]]; then
        id=$(od -An -tx1 -N16 /dev/urandom 2>/dev/null | tr -d ' \n')
        [[ "$id" =~ ^[0-9a-f]{32}$ ]] || return 1
        id="${id:0:12}4${id:13:3}$(printf '%x' $(( (16#${id:16:1} & 3) | 8 )))${id:17}"
    fi
    printf '%s\n' "$id"
}

# Starts the Neo4j graph container (graph ingest); a running one is reused.
ensure_neo4j_container() {
    detect_docker_api_version
    echo -e "${BLUE}🔧 Ensuring the Neo4j container is running...${NC}"

    if [[ -z "${NEO4J_PASSWORD:-}" ]]; then
        load_configuration >/dev/null 2>&1 || true
    fi

    if [[ -z "${NEO4J_PASSWORD:-}" ]]; then
        if [[ ! -f "$REPO_ROOT/Config/ai-config.local.env" ]]; then
            echo -e "${RED}❌ Neo4j configuration is missing: Config/ai-config.local.env${NC}"
            echo ""
            echo "Create it through the interactive setup:"
            echo "  ./doctor.sh setup"
            return 1
        fi

        local configured_password
        configured_password="$(read_local_config_value NEO4J_PASSWORD)"
        if [[ -z "$configured_password" ]]; then
            echo -e "${RED}❌ NEO4J_PASSWORD is empty in Config/ai-config.local.env${NC}"
            echo ""
            echo "Edit Config/ai-config.local.env and set a strong local password:"
            echo "  NEO4J_PASSWORD=<your-local-password>"
            return 1
        fi
        export NEO4J_PASSWORD="$configured_password"
    fi

    ensure_neo4j_image || return 1

    local compose_output already_running=true
    if [[ "$(docker inspect --format '{{.State.Running}}' "$NEO4J_CONTAINER" 2>/dev/null)" != "true" ]]; then
        already_running=false
    fi
    if [[ "$already_running" == true ]]; then
        echo "  Reusing the running Neo4j container; checking health and credentials."
    elif ! compose_output=$(run_compose up -d "$NEO4J_SERVICE" 2>&1); then
        echo -e "${RED}❌ Failed to start the Neo4j container:${NC}"
        printf '%s\n' "$compose_output" | sed 's/^/  /'
        echo ""
        echo -e "${YELLOW}Debug with:${NC}"
        echo "  docker compose ps"
        echo "  docker compose logs --tail=100 $NEO4J_SERVICE"
        return 1
    fi

    # Wait for Neo4j to be healthy
    local max_wait=60
    local waited=0
    echo -ne "  Waiting for $NEO4J_CONTAINER"
    while ! container_exec "$NEO4J_CONTAINER" sh -c \
        'cypher-shell -u neo4j -p "$HEALTHCHECK_PASSWORD" "RETURN 1"' >/dev/null 2>&1; do
        sleep 2
        waited=$((waited + 2))
        echo -ne "."
        if [[ $waited -ge $max_wait ]]; then
            echo -e "\n${RED}❌ $NEO4J_CONTAINER did not become healthy in ${max_wait}s${NC}"
            echo -e "${YELLOW}Container state:${NC}"
            docker inspect --format \
                '  Status={{.State.Status}} ExitCode={{.State.ExitCode}} Error={{.State.Error}} Health={{if .State.Health}}{{.State.Health.Status}}{{else}}n/a{{end}}' \
                "$NEO4J_CONTAINER" 2>&1 || true
            echo ""
            echo -e "${YELLOW}Recent $NEO4J_CONTAINER logs:${NC}"
            docker logs --tail 50 "$NEO4J_CONTAINER" 2>&1 | sed 's/^/  /'
            echo ""
            echo -e "${YELLOW}Debug with:${NC}"
            echo "  docker compose ps"
            echo "  docker compose logs --tail=100 $NEO4J_SERVICE"
            return 1
        fi
    done
    echo -e " ${GREEN}✅${NC}"

    # The loop above authenticates inside the container, which always agrees with itself.
    # graph-ingest connects from the host, so verify that credential separately: Neo4j keeps
    # the password in its data volume, so a reused volume silently outranks NEO4J_AUTH.
    if ! container_exec "$NEO4J_CONTAINER" \
        cypher-shell -u neo4j -p "$NEO4J_PASSWORD" "RETURN 1" >/dev/null 2>&1; then
        echo -e "${RED}❌ NEO4J_PASSWORD does not authenticate against $NEO4J_CONTAINER${NC}"
        echo ""
        echo "The password was fixed when the data volume was first created, and NEO4J_AUTH"
        echo "is ignored on every start after that."
        echo ""
        echo "Either set the value the volume was created with, in Config/ai-config.local.env:"
        echo "  NEO4J_PASSWORD=<existing-password>"
        echo ""
        echo "or discard the graph and let it re-initialise. This also clears the migration"
        echo "graph; parsed artifacts and the SQLite run history are kept:"
        echo "  docker compose rm -sf $NEO4J_SERVICE"
        echo "  docker volume rm $(compose_project_name)_graph_data"
        return 1
    fi
    echo -e "  ${GREEN}✅ Graph credentials accepted${NC}"
}

rekt_log_excerpt() {
    local log="$1"
    grep -aiE 'SEVERE|ERROR|Exception' "$log" 2>/dev/null | tail -n 8 | cut -c1-200 | sed 's/^/      /'
    echo -e "      ${BLUE}Full log: ${log#"$REPO_ROOT"/}${NC}"
}

# The parser repeats one warning per data item, so show each kind once with a count.
rekt_parser_notes() {
    local log="$1" kinds count message
    kinds=$(grep -aE '^\[[^]]*\] \[(SEVERE|WARNING)\] ' "$log" 2>/dev/null \
        | sed -E 's/^\[[^]]*\] \[(SEVERE|WARNING)\] *//; s/[[:space:]]+$//' | cut -c1-140 \
        | sort | uniq -c | sort -rn)
    [[ -n "$kinds" ]] || return 0
    while read -r count message; do
        if (( count > 1 )); then
            echo -e "    ${YELLOW}⚠ parser: $message (×$count)${NC}"
        else
            echo -e "    ${YELLOW}⚠ parser: $message${NC}"
        fi
    done < <(printf '%s\n' "$kinds" | head -n 3)
    local total
    total=$(printf '%s\n' "$kinds" | wc -l | tr -d ' ')
    if (( total > 3 )); then
        echo -e "    ${BLUE}… $((total - 3)) more kind(s) — ${log#"$REPO_ROOT"/}${NC}"
    fi
}

rekt_duration() {
    if (( $1 >= 60 )); then
        printf '%dm %02ds' $(($1 / 60)) $(($1 % 60))
    else
        printf '%ds' "$1"
    fi
}

# One start line and one finish line per stage, so long runs show where time goes.
rekt_stage() {
    rekt_stage_end
    _REKT_STAGE="$1"
    _REKT_STAGE_START=$(date +%s)
    echo -e "\n${CYAN}▶ $1${NC}"
}

rekt_stage_end() {
    [[ -n "${_REKT_STAGE:-}" ]] || return 0
    echo -e "${CYAN}✓ ${_REKT_STAGE} · $(rekt_duration $(( $(date +%s) - _REKT_STAGE_START )))${NC}"
    _REKT_STAGE=""
}

# Result line for one program. Counts come from marker files because parallel jobs
# finish out of order; the estimate assumes the remaining programs take the average so far.
rekt_program_line() {
    local result="$1" rel="$2" started="$3" progress="$4" total="$5"
    local outcome="Failed" icon color label
    [[ -f "$result.status" ]] && IFS=$'\t' read -r outcome _ < "$result.status"
    case "$outcome" in
        Full) icon="✅" color="$GREEN" label="Full" ;;
        NoDialect) icon="✅" color="$GREEN" label="Full (no dialect)" ;;
        Partial) icon="⚠️ " color="$YELLOW" label="Partial" ;;
        RawAst) icon="⚠️ " color="$YELLOW" label="Raw AST only" ;;
        DepsOnly) icon="⚠️ " color="$YELLOW" label="Dependencies only" ;;
        *) icon="❌" color="$RED" label="Failed" ;;
    esac
    if [[ "$outcome" == Partial && -f "$result.closure-pending" ]]; then
        icon="⏳" color="$CYAN" label="COMMAREA pending"
    fi
    local report="$REPO_ROOT/output/rekt/$rel.report" artifacts="" part
    for part in AST:flow_ast CFG:cfg data:data_structures; do
        if [[ -n "$(find "$report/${part#*:}" -type f -size +0 -print -quit 2>/dev/null)" ]]; then
            artifacts+=" ${part%%:*} ✓"
        else
            artifacts+=" ${part%%:*} ✗"
        fi
    done
    local now finished begun progress_text
    now=$(date +%s)
    finished=$(find "$progress" -name '*.done' 2>/dev/null | wc -l | tr -d ' ')
    begun=$(find "$progress" -name '*.start' 2>/dev/null | wc -l | tr -d ' ')
    progress_text="$finished/$total"
    if (( begun > finished )); then
        progress_text+=" · $((begun - finished)) running"
    fi
    if (( finished > 0 && finished < total )); then
        progress_text+=" · ~$(rekt_duration $(( (now - _REKT_STAGE_START) * (total - finished) / finished ))) left"
    fi
    echo -e "  ${color}${icon} ${label}${NC}  ${rel}  ${BLUE}$(rekt_duration $((now - started))) ·${artifacts}  [${progress_text}]${NC}"
}

# Runs one program and prints its block in one piece so parallel output stays readable.
rekt_parse_job() {
    local result="$1" cbl_file="$2" rel="$3" progress="$4" total="$5" lock="$6"
    local started rc
    started=$(date +%s)
    # Sequential verbose runs stream the parser live instead of buffering it.
    if [[ "${REKT_VERBOSE:-false}" == "true" && "${_REKT_STREAM_PROGRAM:-false}" == "true" ]]; then
        rekt_parse_program "$result" "$cbl_file"
        rc=$?
        : > "$result.log"
    else
        rekt_parse_program "$result" "$cbl_file" > "$result.log" 2>&1
        rc=$?
    fi
    : > "$progress/${result##*/}.done"
    until mkdir "$lock" 2>/dev/null; do sleep 0.2; done
    rekt_program_line "$result" "$rel" "$started" "$progress" "$total"
    cat "$result.log"
    rmdir "$lock"
    return "$rc"
}

rekt_parse_start_line() {
    local rel="$1" progress="$2" result="$3" lock="$4"
    : > "$progress/${result##*/}.start"
    until mkdir "$lock" 2>/dev/null; do sleep 0.2; done
    echo -e "  ${BLUE}⋯ parsing ${rel}${NC}"
    rmdir "$lock"
}

# Each top-level folder of source/ is an independent estate; loose files at the source/
# root form the ".root" estate. Estates are preprocessed and staged separately so one
# estate's copybooks or platform contract snapshot can never change another's evidence.
# When programs sit in only one of those groups, source/ is a single estate (".all") so
# layouts such as source/cbl + source/cpy + source/jcl resolve across their folders.
rekt_estate_of() {
    if [[ "${_REKT_SINGLE_ESTATE:-false}" == "true" ]]; then
        printf '.all\n'
        return 0
    fi
    case "$1" in
        */*) printf '%s\n' "${1%%/*}" ;;
        *) printf '.root\n' ;;
    esac
}

rekt_estate_dir() {
    if [[ "$1" == ".root" || "$1" == ".all" ]]; then
        printf '%s\n' "$REPO_ROOT/source"
    else
        printf '%s\n' "$REPO_ROOT/source/$1"
    fi
}

# The platform contract is snapshotted per estate at preprocessing time, so evidence binds
# to that estate's snapshot and editing the shared profile only affects estates rescanned.
rekt_platform_contracts_for() {
    local estate="$1" view="$2"
    if [[ -z "${REKT_PLATFORM_CONTRACTS:-}" ]]; then
        printf '%s\n' "${REKT_PLATFORM_CONTRACTS:-}"
        return 0
    fi
    local rel=".preprocessed/platform-contracts.json"
    [[ "$estate" == ".root" || "$estate" == ".all" ]] || rel="$estate/$rel"
    if [[ "$view" == container ]]; then
        printf '/source/%s\n' "$rel"
    else
        printf '%s/source/%s\n' "$REPO_ROOT" "$rel"
    fi
}

# An estate-specific target profile (contracts/estates/<estate>.json) replaces
# the configured REKT_DEPENDENCY_PROFILE for that estate only, so estates never share contracts.
rekt_dependency_profile_for() {
    local name
    name="$(rekt_estate_name "$1")"
    local estate_profile="$REKT_CONTRACTS_DIR/estates/$name.json"
    if [[ "$name" != .* && -f "$estate_profile" ]]; then
        printf '%s\n' "$estate_profile"
    else
        printf '%s\n' "${REKT_DEPENDENCY_PROFILE:-}"
    fi
}

# Files kept per estate name (contracts/estates/<name>.json, output/rekt/<name>/.commarea-closure.json) name a
# single estate (.all) after the one folder its programs sit in, e.g. source/carddemo.
rekt_estate_name() {
    if [[ "$1" == .all && -n "${_REKT_SINGLE_ESTATE_NAME:-}" ]]; then
        printf '%s\n' "$_REKT_SINGLE_ESTATE_NAME"
    else
        printf '%s\n' "$1"
    fi
}

# CICS resource definitions follow the estate: a configured catalog under the estate wins,
# otherwise the estate's own supplied DFHCSDUP files (*.csd) and resourceDefinitions YAML catalogs
# (*.yaml|*.yml starting a top-level resourceDefinitions: key) are used, so estates never
# resolve transactions or programs from another estate's definitions.
rekt_cics_resources_for() {
    local estate="$1" configured="${REKT_CICS_RESOURCE_DEFINITIONS:-}" item
    local dir="$estate" prefix="/source/$estate/"
    # A single estate (.all) is the whole source/ folder.
    [[ "$estate" != .all ]] || { dir=""; prefix="/source/"; }
    if [[ ( "$estate" == .* && "$estate" != .all ) || ! -d "$REPO_ROOT/source/$dir" ]]; then
        printf '%s\n' "$configured"
        return 0
    fi
    if [[ -n "$configured" ]]; then
        local inside=true; local -a items=()
        IFS=':' read -r -a items <<< "$configured"
        for item in "${items[@]}"; do
            [[ "$item" == "$prefix"* ]] || inside=false
        done
        if [[ "$inside" == true ]]; then
            printf '%s\n' "$configured"
            return 0
        fi
    fi
    local csd
    csd="$(cd "$REPO_ROOT/source/$dir" && {
        find . -path '*/.*' -prune -o -type f -iname '*.csd' -print
        find . -path '*/.*' -prune -o -type f \( -iname '*.yaml' -o -iname '*.yml' \) \
            -exec grep -l '^resourceDefinitions:' {} +
    } | LC_ALL=C sort | sed "s|^\./|$prefix|" | paste -sd: -)"
    printf '%s\n' "${csd:-$configured}"
}

# Db2 table declarations follow the estate: an explicit REKT_SQL_DECLARATIONS wins ("none" turns them
# off); otherwise the estate's non-program members holding EXEC SQL DECLARE ... TABLE or CREATE TABLE DDL
# (.sql/.ddl files, SPUFI input, JCL instream data) are used. A DECLARE TABLE wins over DDL for the same table.
rekt_sql_declarations_for() {
    local estate="$1" dir="$1" prefix="/source/$1/"
    if [[ "${REKT_SQL_DECLARATIONS+x}" == x ]]; then
        if [[ "$REKT_SQL_DECLARATIONS" == none ]]; then printf '\n'; else printf '%s\n' "$REKT_SQL_DECLARATIONS"; fi
        return 0
    fi
    [[ "$estate" != .all ]] || { dir=""; prefix="/source/"; }
    if [[ ( "$estate" == .* && "$estate" != .all ) || ! -d "$REPO_ROOT/source/$dir" ]]; then
        printf '\n'
        return 0
    fi
    (cd "$REPO_ROOT/source/$dir" && find . -path '*/.*' -prune -o -type f -print0 \
        | xargs -0 grep -liE 'EXEC[[:space:]]+SQL[[:space:]]+DECLARE[[:space:]]+[^[:space:]]+[[:space:]]+TABLE|CREATE[[:space:]]+(GLOBAL[[:space:]]+TEMPORARY[[:space:]]+)?TABLE([[:space:]]|$)' 2>/dev/null \
        | while IFS= read -r file; do
            grep -qiE 'PROCEDURE[[:space:]]+DIVISION' "$file" || printf '%s\n' "$file"
        done | LC_ALL=C sort | sed "s|^\./|$prefix|" | paste -sd: -)
}

# Estate JCL with IDCAMS steps: the parser reads DEFINE CLUSTER/ALTERNATEINDEX/PATH for CSD file lengths.
rekt_vsam_definitions_for() {
    local estate="$1" dir="$1" prefix="/source/$1/"
    [[ "$estate" != .all ]] || { dir=""; prefix="/source/"; }
    [[ ( "$estate" == .* && "$estate" != .all ) || ! -d "$REPO_ROOT/source/$dir" ]] && return 0
    (cd "$REPO_ROOT/source/$dir" && find . -path '*/.*' -prune -o -type f \( -iname '*.jcl' -o -iname '*.prc' \) -print0 \
        | xargs -0 grep -lis 'PGM=IDCAMS' | LC_ALL=C sort | sed "s|^\./|$prefix|" | paste -sd: -)
}

# One line per estate: which dependency inputs were found or configured, so a gap is visible up front.
rekt_print_estate_inputs() {
    local estate="$1" contracts_dir="$REPO_ROOT/contracts" list profile platform
    _rekt_input_files() { [[ -z "$1" ]] && printf 'none' || printf '%s file(s)' "$(tr ':' '\n' <<<"$1" | grep -c .)"; }
    list="CICS definitions: $(_rekt_input_files "$(rekt_cics_resources_for "$estate")")"
    [[ -z "${REKT_CICS_RESOURCE_DEFINITIONS:-}" ]] || list+=" (setting)"
    list+=" · Db2 declarations: $(_rekt_input_files "$(rekt_sql_declarations_for "$estate")")"
    [[ "${REKT_SQL_DECLARATIONS+x}" != x ]] || list+=" (setting)"
    list+=" · VSAM (IDCAMS JCL): $(_rekt_input_files "$(rekt_vsam_definitions_for "$estate")")"
    profile="$(rekt_dependency_profile_for "$estate")"
    case "$profile" in
        "") profile="off" ;;
        "$contracts_dir/ibm-platform-services-v1.json") profile="built-in" ;;
        "$contracts_dir/estates/"*) profile="estate (${profile##*/})" ;;
        *) profile="setting (${profile##*/})" ;;
    esac
    platform="${REKT_PLATFORM_CONTRACTS:-}"
    case "$platform" in
        "") platform="off" ;;
        "$contracts_dir/cics-terminal-and-bms-v1.json") platform="built-in" ;;
        *) platform="setting (${platform##*/})" ;;
    esac
    echo -e "  ${BLUE}[$estate] Found: $list · IBM services: $profile · DFHAID/DFHBMSCA: $platform${NC}"
}

rekt_source_programs() {
    ensure_lma_cli || return 1
    lma_cli doctor-report source-programs "$REPO_ROOT/source"
}

rekt_programs_in_estate() {
    local rel
    while IFS= read -r rel; do
        [[ -n "$rel" && "$(rekt_estate_of "$rel")" == "$2" ]] && printf '%s\n' "$rel"
    done < "$1"
    return 0
}

# One emit per estate, so each keeps its own copybooks, CICS definitions and platform contract.
# Starforge reads source/ in place (no staging, no container); the tree is copied out per program.
run_starforge_emit() {
    local tree="$1" estate status=0
    shift
    rm -rf "$tree"
    starforge_rules_args
    if (( ${#_STARFORGE_RULES_ARGS[@]} > 0 )); then
        local -a rule_labels=()
        local rule_idx
        for (( rule_idx = 1; rule_idx < ${#_STARFORGE_RULES_ARGS[@]}; rule_idx += 2 )); do
            rule_labels+=("${_STARFORGE_RULES_ARGS[$rule_idx]#"$REPO_ROOT"/}")
        done
        echo -e "  ${BLUE}Starforge: using taught rules from $(IFS=', '; printf '%s' "${rule_labels[*]}")${NC}"
    fi
    for estate in "$@"; do
        echo -e "  ${BLUE}[$estate] Starforge: parsing in-process (no container)${NC}"
        local -a scope_args=()
        # .root is source/ itself; its estate is the loose files, not the estate folders beside them.
        [[ "$estate" != .root ]] || scope_args=(--scope top-level)
        starforge_cli emit --source "$(rekt_estate_dir "$estate")" --out "$tree/$estate" ${scope_args[@]+"${scope_args[@]}"} \
            ${_STARFORGE_RULES_ARGS[@]+"${_STARFORGE_RULES_ARGS[@]}"} || status=$?
        # Exit 1 lists programs that threw; they fail on their own below, the rest still parse.
        if (( status > 1 )); then
            echo -e "${RED}❌ [$estate] Starforge emit failed (exit $status).${NC}" >&2
            return 1
        fi
        status=0
    done
}

# Starforge and taught rules name a program <estate folder>/<path in estate>; doctor names it by its path in source/.
starforge_display_path() {
    local estate_dir source_file
    estate_dir="$(rekt_estate_dir "$(rekt_estate_of "$1")")"
    source_file="$REPO_ROOT/source/$1"
    printf '%s/%s\n' "$(basename "$estate_dir")" "${source_file#"$estate_dir"/}"
}

# Programs a taught notProgram rule excluded from the emit in <tree>, as Starforge names them.
starforge_not_programs() {
    local tree="$1" estate
    shift
    for estate in "$@"; do
        [[ -f "$tree/$estate/not-programs.txt" ]] && cat "$tree/$estate/not-programs.txt"
    done
    return 0
}

# The folders a Starforge parse reads, decided as in run_rekt_parse_impl (one group of programs
# means one estate, source/). teach-parser must read the same folders: taught notProgram paths
# start with the folder name.
starforge_estate_dirs() {
    local programs groups estate
    programs="$(rekt_source_programs)" || return 1
    [[ -n "$programs" ]] || return 0
    groups="$(while IFS= read -r rel; do [[ -n "$rel" ]] && rekt_estate_of "$rel"; done <<< "$programs" | sort -u)"
    if (( $(grep -c . <<< "$groups") <= 1 )); then
        rekt_estate_dir .all
    else
        while IFS= read -r estate; do rekt_estate_dir "$estate"; done <<< "$groups"
    fi
}

# STARFORGE_TEACH: auto (default) teaches after a Starforge parse once you have agreed for the estate,
# review decides group by group, off only lists what could not be read.
starforge_teach_mode() {
    local mode
    mode="$(resolve_runtime_setting STARFORGE_TEACH auto)"
    case "$mode" in
        auto|review|off) printf '%s' "$mode" ;;
        *)
            echo -e "${YELLOW}⚠️  STARFORGE_TEACH='$mode' is not auto, review or off; using review.${NC}" >&2
            printf 'review' ;;
    esac
}

# ./doctor.sh teach-parser [run|report|list|remove <id>|promote <id>|share <id>|forget]. See docs/teach-the-parser.md.
run_teach_parser() {
    local sub="${1:-run}"
    (( $# == 0 )) || shift
    case "$sub" in
        run|report|list|remove|promote|share|forget) ;;
        *)
            echo -e "${RED}❌ Usage: ./doctor.sh teach-parser [run [--review]|report|list|remove <id>|promote <id>|share <id> [--github]|forget]${NC}" >&2
            return 2 ;;
    esac
    ensure_lma_cli || return 1
    local -a args=("$sub")
    if [[ "$sub" == forget ]]; then
        (cd "$REPO_ROOT" && lma_cli teach-parser forget)
        return
    fi
    if [[ "$sub" == run && "$(starforge_teach_mode)" == review && " $* " != *" --review "* ]]; then
        args+=(--review)
    fi
    if [[ "$sub" == run || "$sub" == report || "$sub" == share || "$sub" == promote ]]; then
        local dirs dir
        dirs="$(starforge_estate_dirs)" || return 1
        if [[ -z "$dirs" && "$sub" != share && "$sub" != promote ]]; then
            echo -e "${RED}❌ No COBOL programs in source/.${NC}" >&2
            return 1
        fi
        while IFS= read -r dir; do [[ -n "$dir" ]] && args+=(--source "$dir"); done <<< "$dirs"
    fi
    if [[ "$sub" == run ]] && ! { load_configuration >/dev/null && load_ai_config >/dev/null 2>&1; }; then
        echo -e "${RED}❌ No AI configuration. Run ./doctor.sh setup first.${NC}" >&2
        return 1
    fi
    local shared
    shared="$(starforge_shared_rules_file)"
    (cd "$REPO_ROOT" && lma_cli teach-parser "${args[@]}" "$@" --rules "$(starforge_rules_file)" --shared-rules "${shared:-none}")
}

starforge_rules_checksum() {
    local shared rules
    shared="$(starforge_shared_rules_file)"
    rules="$(starforge_rules_file)"
    [[ -n "$shared" && -f "$shared" ]] && cksum < "$shared"
    [[ -n "$rules" && -f "$rules" ]] && cksum < "$rules"
    return 0
}

# After a Starforge parse: list the code it could not read and teach it (STARFORGE_TEACH). <rerun> is
# the command to repeat when new rules are saved; "hint" prints the command instead of teaching.
starforge_offer_teach() {
    local rerun="$1" mode="${2:-teach}" next_cmd="${3:-${1//_/-}}" report before choice teach rc=0
    [[ "$PARSER_ENGINE" == starforge ]] || return 0
    if [[ -f "$REPO_ROOT/output/rekt/.work/teach-report.txt" ]]; then
        report="$(cat "$REPO_ROOT/output/rekt/.work/teach-report.txt")"
    else
        report="$(run_teach_parser report 2>/dev/null)" || return 0
    fi
    grep -q '^Places it could not read' <<< "$report" || return 0
    echo ""
    echo -e "${CYAN}Starforge could not read some code. Programs with these places are Partial:${NC}"
    grep -v '^Teach Starforge these' <<< "$report" | grep -v '^$' | sed 's/^/  /'
    teach="$(starforge_teach_mode)"
    if [[ "$mode" != teach || "$teach" == off ]]; then
        [[ "$teach" == off ]] && echo -e "  ${BLUE}Teaching is off (STARFORGE_TEACH=off).${NC}"
        echo -e "  ${BLUE}To teach Starforge with your own AI endpoint: ./doctor.sh teach-parser${NC}"
        return 0
    fi
    if ! (load_configuration >/dev/null && load_ai_config >/dev/null 2>&1); then
        echo -e "  ${BLUE}No AI endpoint configured yet. Run ./doctor.sh setup, then: ./doctor.sh teach-parser${NC}"
        return 0
    fi
    before="$(starforge_rules_checksum)"
    if [[ "$teach" == auto ]]; then
        echo ""
        run_teach_parser run || rc=$?
    else
        if [[ ! -t 0 ]]; then
            echo -e "  ${BLUE}To teach Starforge with your own AI endpoint: ./doctor.sh teach-parser${NC}"
            return 0
        fi
        echo ""
        echo -e "  ${GREEN}1)${NC} Teach Starforge with my AI endpoint (shows what would be sent and asks first)"
        echo -e "  ${GREEN}2)${NC} Skip (default)"
        printf '  Choice [2]: '
        read -r choice || choice=""
        if [[ "$choice" != 1 ]]; then
            echo -e "  ${BLUE}Whenever you are ready: ./doctor.sh teach-parser${NC}"
            return 0
        fi
        run_teach_parser run || rc=$?
    fi
    if [[ "$(starforge_rules_checksum)" == "$before" ]]; then
        (( rc != 0 )) || echo -e "  ${BLUE}Whenever you are ready: ./doctor.sh teach-parser${NC}"
        return 0
    fi
    echo ""
    if [[ "$teach" == review ]]; then
        printf '  Parse again with the new rules now? [Y/n]: '
        read -r choice || choice=""
        if [[ "$choice" =~ ^[Nn] ]]; then
            echo -e "  ${BLUE}The next parse uses them: ./doctor.sh ${next_cmd}${NC}"
            return 0
        fi
    else
        echo -e "  ${BLUE}New rules saved; parsing again with them.${NC}"
    fi
    # Cached results were made without the new rules.
    _REKT_INCREMENTAL=false "run_$rerun" || return $?
    starforge_offer_teach "$rerun" hint
}

starforge_place_report() {
    local tree="$1" rel_program="$2" err_log="$3"
    local from to
    from="$tree/$(rekt_estate_of "$rel_program")/$(starforge_display_path "$rel_program")"
    to="$REPO_ROOT/output/rekt/$rel_program"
    if [[ ! -f "$from-deps.json" ]]; then
        echo "starforge: no output for $rel_program; see the emit errors above" >> "$err_log"
        return 1
    fi
    if [[ -d "$to.report" ]]; then
        echo -e "${RED}Refusing to replace unpreserved report: $to.report${NC}" >&2
        return 1
    fi
    mkdir -p "$(dirname "$to")"
    # Copied, not moved: the COMMAREA closure pass may place the same program again.
    cp "$from-deps.json" "$to-deps.json" || return 1
    [[ ! -d "$from.report" ]] || cp -R "$from.report" "$to.report" || return 1
}

# Resource lists name container paths (/source/...); Starforge reads the same files from the host checkout.
starforge_host_paths() {
    local list="$1"
    if [[ "$list" == /source/* ]]; then
        printf '%s\n' "$REPO_ROOT${list//:\/source\//:$REPO_ROOT/source/}"
    else
        printf '%s\n' "$list"
    fi
}

# Appends <option> <file> to the caller's profile_args once per file of a ':'-joined list. On Git Bash
# each path must reach cygpath alone; a joined list comes out as one broken path.
starforge_add_list_args() {
    local option="$1" item
    local -a items=()
    [[ -z "$2" ]] || IFS=':' read -r -a items <<< "$2"
    for item in ${items[@]+"${items[@]}"}; do
        [[ -z "$item" ]] || profile_args+=("$option" "$item")
    done
    return 0
}

# Dependency export: the same search view, staging and
# contracts, but the native export comes from Starforge's own parse (host paths, no container).
starforge_export_dependencies() {
    local rel_program="$1" err_log="$2"
    local export_status=0 estate dependency_profile
    estate="$(rekt_estate_of "$rel_program")"
    local estate_staging="$REPO_ROOT/source/.rekt-staging/$estate"
    local -a profile_args=()
    dependency_profile="$(rekt_dependency_profile_for "$estate")"
    [[ -z "$dependency_profile" ]] || profile_args=(--profile "$dependency_profile")
    local cics_definitions vsam_definitions
    cics_definitions="$(starforge_host_paths "$(rekt_cics_resources_for "$estate")")"
    vsam_definitions="$(starforge_host_paths "$(rekt_vsam_definitions_for "$estate")")"
    starforge_add_list_args --cics-definitions "$cics_definitions"
    starforge_add_list_args --vsam-definitions "$vsam_definitions"
    local sql_declarations sql_host_paths=""
    sql_declarations="$(rekt_sql_declarations_for "$estate")"
    [[ -z "$sql_declarations" ]] || sql_host_paths="$(starforge_host_paths "$sql_declarations")"
    starforge_add_list_args --sql-declarations "$sql_host_paths"
    [[ -z "${REKT_PLATFORM_CONTRACTS:-}" ]] || profile_args+=(--platform-contracts "$(rekt_platform_contracts_for "$estate" host)")
    local closure
    closure="$REPO_ROOT/output/rekt/$(rekt_estate_name "$estate")/.commarea-closure.json"
    if [[ "${rekt_commarea_pass:-false}" == true && -f "$closure" ]]; then
        profile_args+=(--commarea-closure "$closure")
    fi
    if lma_cli rekt-evidence dependency-search-view \
        --staging-root "$estate_staging" --relative-path "$rel_program" 2>>"$err_log"; then
        [[ "${REKT_VERBOSE:-false}" != "true" ]] || echo "  Exporting dependencies (Starforge): $rel_program"
        starforge_rules_args
        starforge_cli native-export \
            --program "$estate_staging/.dependency-input/$rel_program/$(basename "$rel_program")" \
            --copybooks "$estate_staging" "${profile_args[@]}" \
            ${_STARFORGE_RULES_ARGS[@]+"${_STARFORGE_RULES_ARGS[@]}"} \
            --out "$REPO_ROOT/output/rekt/${rel_program}-deps.json" 2>>"$err_log" || export_status=$?
    else
        export_status=24
    fi
    (
        local -a evidence_args=()
        if [[ "${REKT_PLATFORM_CONTRACTS+x}" == x ]]; then
            export REKT_PLATFORM_CONTRACTS="$(rekt_platform_contracts_for "$estate" host)"
        fi
        if [[ -n "$dependency_profile" ]]; then
            export REKT_DEPENDENCY_PROFILE="$dependency_profile"
        fi
        if [[ -n "$sql_host_paths" ]]; then
            evidence_args+=(--sql-declarations "$(lma_cli_native_path_list "$sql_host_paths")")
        fi
        unset REKT_SQL_DECLARATIONS
        lma_cli_run "$_LMA_CLI_ASSEMBLY" rekt-evidence write \
            --source-root "$REPO_ROOT/source" --relative-path "$rel_program" \
            --staging-root "$estate_staging" --parser-source-root "$REPO_ROOT/source" \
            --output-root "$REPO_ROOT/output/rekt" --engine starforge \
            --export-exit-code "$export_status" ${evidence_args[@]+"${evidence_args[@]}"}
    ) || return 1
    return "$export_status"
}

native_activity_program() {
    [[ -n "${_REKT_ACTIVITY_PATH:-}" ]] || return 0
    ensure_lma_cli || return 1
    lma_cli rekt-activity program "$_REKT_ACTIVITY_PATH" \
        --program "$1" --status "$2" --source-root "$REPO_ROOT/source" \
        --output-root "$REPO_ROOT/output/rekt" || echo "Warning: native program journal update failed" >&2
}

native_activity_stage() {
    [[ -n "${_REKT_ACTIVITY_PATH:-}" ]] || return 0
    ensure_lma_cli || return 1
    lma_cli rekt-activity stage "$_REKT_ACTIVITY_PATH" --stage "$1"
}

# Records the parser engine, estates and taught rules file of this parse for the portal's AI Loop.
native_activity_parser() {
    [[ -n "${_REKT_ACTIVITY_PATH:-}" ]] || return 0
    ensure_lma_cli || return 1
    starforge_rules_args
    local -a parser_args=(--engine starforge)
    local estate
    for estate in "$@"; do
        parser_args+=(--estate "$estate")
    done
    lma_cli rekt-activity parser "$_REKT_ACTIVITY_PATH" "${parser_args[@]}" \
        ${_STARFORGE_RULES_ARGS[@]+"${_STARFORGE_RULES_ARGS[@]}"} || echo "Warning: native parser journal update failed" >&2
}

run_native_activity() (
    # Subshell confines signal/exit traps and journal identity to this invocation.
    local operation="$1" stage="$2" implementation="$3"
    ensure_lma_cli || return 1
    _REKT_ACTIVITY_PATH=$(lma_cli rekt-activity start \
        "$REPO_ROOT/output/rekt-scans" --command "$operation" --stage "$stage") || return 1
    trap 'exit 130' INT
    trap 'exit 143' TERM
    trap 'rc=$?; lma_cli rekt-activity finish "$_REKT_ACTIVITY_PATH" --exit-code "$rc"' EXIT
    local native_log
    native_log="$(dirname "$_REKT_ACTIVITY_PATH")/native.log"
    export LMA_HELPER_CRASH_LOG
    LMA_HELPER_CRASH_LOG="$(dirname "$_REKT_ACTIVITY_PATH")/helper-crashes.log"
    # Both streams go to the log, but stderr stays stderr for callers.
    "$implementation" > >(tee -a "$native_log") 2> >(tee -a "$native_log" >&2)
    local rc=$?
    # A crashed helper means missing evidence even when its caller carried on.
    if [[ -s "$LMA_HELPER_CRASH_LOG" ]]; then
        echo -e "${RED}❌ $(grep -c '^=== ' "$LMA_HELPER_CRASH_LOG") internal helper crash(es) in this run; its results are incomplete. Details: $LMA_HELPER_CRASH_LOG${NC}" \
            | tee -a "$native_log" >&2
        (( rc != 0 )) || rc=1
    fi
    return "$rc"
)

run_rekt_parse() {
    if [[ -n "${_REKT_ACTIVITY_PATH:-}" ]]; then
        native_activity_stage "Native parsing" || return 1
        run_rekt_parse_impl
    else
        run_native_activity rekt-parse "Native parsing" run_rekt_parse_impl
    fi
}

run_rekt_parse_impl() {
    echo -e "${CYAN}╔══════════════════════════════════════════════════════════════╗${NC}"
    echo -e "${CYAN}║   Cobol-REKT: Parse COBOL → AST/CFG/Data JSON              ║${NC}"
    echo -e "${CYAN}╚══════════════════════════════════════════════════════════════╝${NC}"

    # The portal resolves the estate through COBOL_SOURCE_FOLDER while this script parses
    # source/. When they disagree the parse succeeds and every portal view reads empty,
    # with nothing to explain why.
    local configured_source
    configured_source="$(resolve_runtime_setting COBOL_SOURCE_FOLDER source)"
    if [[ "$configured_source" != "source" ]]; then
        echo -e "${RED}❌ COBOL_SOURCE_FOLDER is '$configured_source' but the parser reads source/${NC}"
        echo ""
        echo "Artifacts would be written for source/ while the portal reads"
        echo "$configured_source/, leaving every modernization view empty."
        echo ""
        echo "Set this in Config/ai-config.local.env:"
        echo "  COBOL_SOURCE_FOLDER=\"source\""
        return 1
    fi

    local cobol_count
    cobol_count=$(find "$REPO_ROOT/source" \
        \( -name "*.cbl" -o -name "*.CBL" -o -name "*.cob" -o -name "*.COB" \) \
        ! -path "*/.rekt-staging/*" \
        ! -path "*/.preprocessed/*" \
        2>/dev/null | wc -l | tr -d ' ')
    local copy_count
    copy_count=$(find "$REPO_ROOT/source" \
        \( -name "*.cpy" -o -name "*.CPY" -o -name "*.dcl" -o -name "*.DCL" \) \
        ! -path "*/.rekt-staging/*" \
        ! -path "*/.preprocessed/*" \
        2>/dev/null | wc -l | tr -d ' ')

    echo -e "${BLUE}  Found: ${cobol_count} programs, ${copy_count} copybooks${NC}"
    echo -e "${BLUE}  Parser engine: ${PARSER_ENGINE} (PARSER_ENGINE)${NC}"
    if [[ -n "${_REKT_ACTIVITY_PATH:-}" && -z "${_REKT_PROGRAM_FILTER:-}" ]]; then
        lma_cli rekt-activity stage "$_REKT_ACTIVITY_PATH" \
            --stage "Native parsing" --expected-programs "$cobol_count" || return 1
    fi
    rm -f "$REPO_ROOT/output/rekt/.work/teach-report.txt" "$REPO_ROOT/output/rekt/.work/degraded-count.txt"

    if [[ "$cobol_count" -eq 0 ]]; then
        local jcl_dir
        jcl_dir="$(jcl_source_dir)" || return 1
        if [[ -z "$(find -L "$jcl_dir" -type f -iname '*.jcl' -print -quit 2>/dev/null)" ]]; then
            echo -e "${RED}❌ No COBOL programs in source/ or .jcl files under $jcl_dir.${NC}"
            return 1
        fi
        if [[ -n "${_REKT_PROGRAM_FILTER:-}" ]]; then
            echo -e "${RED}❌ A COBOL program filter cannot be used for a JCL-only scan.${NC}"
            return 1
        fi
        echo -e "${BLUE}  No COBOL programs; scanning JCL only.${NC}"
        rekt_stage "JCL scan"
        scan_rekt_jcl || return 1
        rekt_stage_end
        return 0
    fi

    validate_rekt_jcl_source || return 1
    rekt_stage "Prepare sources (preprocessing, staging)"
    ensure_lma_cli || return 1

    # Use the same exclusion policy for preprocessing, identity checks and staging.
    # Unproven generated definitions remain missing, even when no genuine replacement exists.
    local shadowed_copybooks_file
    mkdir -p "$REPO_ROOT/output/rekt/.work"
    shadowed_copybooks_file="$REPO_ROOT/output/rekt/.work/shadowed-copybooks-$$.txt"
    lma_cli rekt-evidence shadowed-copybooks --source-root "$REPO_ROOT/source" > "$shadowed_copybooks_file" || return 1
    export REKT_SHADOWED_COPYBOOKS_FILE="$shadowed_copybooks_file"
    if [[ -s "$shadowed_copybooks_file" ]]; then
        echo -e "  ${YELLOW}Excluded placeholder/unverified definitions (genuine input still required):${NC}"
        local shadowed
        while IFS= read -r shadowed; do
            echo -e "    ${BLUE}↳ ${shadowed#"$REPO_ROOT/source/"}${NC}"
        done < "$shadowed_copybooks_file"
    fi

    local rekt_programs_file="$REPO_ROOT/output/rekt/.work/rekt-programs-$$.txt"
    rekt_source_programs > "$rekt_programs_file" || return 1

    # Decided from every program, not the filter, so a filtered scan stages the same estates.
    local _REKT_SINGLE_ESTATE=false _REKT_SINGLE_ESTATE_NAME=""
    local program_groups
    program_groups=$(while IFS= read -r _rel; do rekt_estate_of "$_rel"; done < "$rekt_programs_file" | sort -u)
    if [[ "$(grep -c . <<< "$program_groups")" -le 1 ]]; then
        _REKT_SINGLE_ESTATE=true
        _REKT_SINGLE_ESTATE_NAME="$program_groups"
    else
        local _folder
        for _folder in "$REPO_ROOT"/source/*/; do
            _folder="$(basename "$_folder")"
            grep -q "^$_folder/" "$rekt_programs_file" && continue
            if [[ -n "$(find "$REPO_ROOT/source/$_folder" -type f \( -iname '*.cpy' -o -iname '*.dcl' -o -iname '*.bms' \) \
                ! -path '*/.preprocessed/*' -print -quit 2>/dev/null)" ]]; then
                echo -e "  ${YELLOW}⚠️  source/$_folder has copybooks or maps but no programs, and source/ holds several estates,${NC}"
                echo -e "     ${YELLOW}so no estate reads it. Move it into the estate folder that uses it.${NC}"
            fi
        done
    fi

    # Resolve the optional program filter to exact source-relative program paths.
    local rekt_filter_file=""
    local rekt_filter_active=false
    if [[ -n "${_REKT_PROGRAM_FILTER:-}" ]]; then
        rekt_filter_active=true
        local filter_resolution_output=""
        if ! filter_resolution_output=$(printf '%s' "$_REKT_PROGRAM_FILTER" | lma_cli doctor-report program-filter "$rekt_programs_file"); then
            echo -e "${RED}❌ Invalid _REKT_PROGRAM_FILTER.${NC}"
            while IFS= read -r line; do
                [[ -z "$line" ]] && continue
                echo -e "    ${YELLOW}↳ ${line}${NC}"
            done <<< "$filter_resolution_output"
            return 1
        fi
        rekt_filter_file="$REPO_ROOT/output/rekt/.work/rekt-program-filter-$$.txt"
        printf '%s\n' "$filter_resolution_output" > "$rekt_filter_file"
        local filter_count filter_summary
        filter_count=$(grep -c . "$rekt_filter_file")
        filter_summary="$filter_count program(s)"
        # Long filters (a whole estate) would flood the log; short ones stay readable in full.
        if (( filter_count <= 5 )); then
            filter_summary+=": $(paste -sd, - < "$rekt_filter_file" | sed 's/,/, /g')"
        fi
        echo -e "  ${BLUE}REKT program filter: ${filter_summary}${NC}"
        if [[ -n "${_REKT_ACTIVITY_PATH:-}" ]]; then
            local selected_count
            selected_count=$(wc -l < "$rekt_filter_file" | tr -d '[:space:]')
            lma_cli rekt-activity stage "$_REKT_ACTIVITY_PATH" \
                --stage "Native parsing" --expected-programs "$selected_count" || return 1
        fi
    fi

    local rekt_estates_list
    if [[ "$rekt_filter_active" == "true" ]]; then
        rekt_estates_list=$(while IFS= read -r _rel; do rekt_estate_of "$_rel"; done < "$rekt_filter_file" | sort -u)
    else
        rekt_estates_list=$(while IFS= read -r _rel; do rekt_estate_of "$_rel"; done < "$rekt_programs_file" | sort -u)
    fi
    local -a rekt_estates=()
    local _estate_key
    while IFS= read -r _estate_key; do
        [[ -n "$_estate_key" ]] && rekt_estates+=("$_estate_key")
    done <<< "$rekt_estates_list"
    echo -e "  ${BLUE}Estates (parsed independently): ${rekt_estates[*]}${NC}"
    native_activity_parser ${rekt_estates[@]+"${rekt_estates[@]}"}

    # The scan cache is keyed by basename, so duplicates are checked across all estates.
    local program_duplicates_output
    program_duplicates_output=$(lma_cli doctor-report program-duplicates "$rekt_programs_file")
    local duplicate_program_basenames=""
    while IFS=$'\t' read -r issue basename _paths; do
        if [[ "$issue" == "program-duplicate" ]]; then
            duplicate_program_basenames="$duplicate_program_basenames $basename"
        fi
    done <<< "$program_duplicates_output"

    # Programs are staged at their source-relative path under their estate, next to that
    # estate's copybooks only. The container sees this as /source/.rekt-staging/<estate>.
    local staging_base="$REPO_ROOT/source/.rekt-staging"
    rm -rf "$staging_base" 2>/dev/null || true
    # A failed clean leaves the previous run staged, and the next parse then reports success
    # while emitting a fraction of the artifacts. Refuse rather than degrade silently.
    if [[ -d "$staging_base" && -n "$(ls -A "$staging_base" 2>/dev/null)" ]]; then
        echo -e "${RED}❌ Could not clear $staging_base${NC}"
        echo ""
        echo "Stale staging makes the parse emit far fewer artifacts than it reports."
        echo "The container mounts /source read-only, so clear it from the host:"
        echo "  rm -rf source/.rekt-staging"
        return 1
    fi
    mkdir -p "$staging_base"
    local parser_run_identity
    parser_run_identity=$(new_run_identity) || return 1

    local estate estate_dir estate_staging preprocessed_dir estate_top_only
    local -a estate_find=()

    stage_copybook_file() {
        local src_file="$1"
        local file_name
        file_name="$(basename "$src_file")"
        local target="$estate_staging/$file_name"
        lma_cli rekt-evidence stage \
            --source "$src_file" --target "$target" --transformed "$preprocessed_dir/$file_name" || true
    }

    stage_program_file() {
        local src_file="$1"
        local file_name
        file_name="$(basename "$src_file")"
        local rel_path="${src_file#"$REPO_ROOT/source/"}"
        local target="$estate_staging/$rel_path"
        local transformed="$preprocessed_dir/${src_file#"$estate_dir/"}"
        [[ -f "$transformed" ]] || transformed="$preprocessed_dir/$file_name"
        mkdir -p "$(dirname "$target")"
        lma_cli rekt-evidence stage \
            --source "$src_file" --target "$target" --transformed "$transformed" || return 1
    }

    local identity_check_output=""
    for estate in "${rekt_estates[@]}"; do
        estate_dir="$(rekt_estate_dir "$estate")"
        estate_staging="$staging_base/$estate"
        preprocessed_dir="$estate_dir/.preprocessed"
        estate_find=()
        estate_top_only=false
        if [[ "$estate" == ".root" ]]; then
            # Loose root files are one estate; the folders beside them are other estates.
            estate_find=(-maxdepth 1)
            estate_top_only=true
        fi

        # Preprocess files that need IMS/DLI or dialect compatibility transformations
        echo -e "${BLUE}  [$estate] Running preprocessor for IMS/DLI and dialect compatibility...${NC}"
        if [[ -x "$REPO_ROOT/tools/preprocess-for-rekt.sh" ]]; then
            # A failed preprocess leaves stale or partial sources that would still parse.
            if ! REKT_SOURCE_TOP_LEVEL_ONLY="$estate_top_only" \
                "$REPO_ROOT/tools/preprocess-for-rekt.sh" "$estate_dir"; then
                echo -e "${RED}❌ [$estate] Preprocessing failed; not parsing stale sources.${NC}" >&2
                return 1
            fi
            if [[ -d "$preprocessed_dir" ]]; then
                local preproc_count=0
                local pp_p
                for pp_p in cbl cob cpy dcl; do
                    local hits
                    hits=$(find "$preprocessed_dir" \
                        \( -name .previous -o -name aliases \) -prune -o -type f \
                        \( -name "*.${pp_p}" -o -name "*.$(echo $pp_p | tr 'a-z' 'A-Z')" \) -print 2>/dev/null | wc -l | tr -d ' ')
                    preproc_count=$((preproc_count + hits))
                done
                if [[ "$preproc_count" -gt 0 ]]; then
                    echo -e "  ${GREEN}✅ Preprocessed ${preproc_count} file(s) for rekt compatibility${NC}"
                fi
            fi
        fi

        rekt_print_estate_inputs "$estate"
        local estate_identity=""
        if ! estate_identity=$(REKT_SOURCE_TOP_LEVEL_ONLY="$estate_top_only" lma_cli rekt-source-identity \
            "$estate_dir" "$preprocessed_dir" "$shadowed_copybooks_file"); then
            echo -e "${RED}❌ Source identity collisions in estate '$estate' prevent safe staging.${NC}"
            local -a _fields
            while IFS=$'\t' read -r -a _fields; do
                [[ ${#_fields[@]} -lt 2 ]] && continue
                case "${_fields[0]}" in
                    copybook-collision)
                        echo -e "  ${RED}copybook basename collision:${NC} ${_fields[1]}"
                        echo -e "    ${YELLOW}The parser resolves COPY by name from one folder, and these copies differ.${NC}"
                        ;;
                    copybook-collision-users)
                        if [[ ${#_fields[@]} -gt 2 ]]; then
                            echo -e "    ${YELLOW}named by:${NC} ${_fields[*]:2}"
                        fi
                        continue
                        ;;
                    preprocessed-program-collision)
                        echo -e "  ${RED}preprocessed program basename collision:${NC} ${_fields[1]}"
                        echo -e "    ${YELLOW}An unbound legacy flat rewrite exists for this basename; regenerate source-relative preprocessing.${NC}"
                        ;;
                    *) continue ;;
                esac
                local _path
                for _path in "${_fields[@]:2}"; do
                    echo -e "    ${YELLOW}↳ ${_path}${NC}"
                done
            done <<< "$estate_identity"
            echo ""
            echo "Rename one copy within the estate, or split it into separate top-level folders."
            return 1
        fi
        identity_check_output="${identity_check_output:+$identity_check_output$'\n'}$estate_identity"

        mkdir -p "$estate_staging"
        : > "$estate_staging/.generated-stubs"

        # Collect the estate's copybooks (recursive) into its flat staging root.
        while IFS= read -r cpyfile; do
            grep -qxF "$cpyfile" "$shadowed_copybooks_file" && continue
            stage_copybook_file "$cpyfile"
        done < <(find "$estate_dir" ${estate_find[@]+"${estate_find[@]}"} \( -name "*.cpy" -o -name "*.CPY" -o -name "*.dcl" -o -name "*.DCL" \) \
            ! -path "*/.rekt-staging/*" \
            ! -path "*/.preprocessed/*" \
            ! -path "*/.convert-*")

        # Stage eight-character aliases of genuine copybooks.
        if [[ -d "$preprocessed_dir/aliases" ]]; then
            while IFS= read -r alias_cpy; do
                if grep -qF "$REKT_STUB_MARKER" "$alias_cpy"; then
                    echo -e "  ${YELLOW}Ignoring generated placeholder alias: $alias_cpy${NC}"
                    continue
                fi
                local alias_name
                alias_name="$(basename "$alias_cpy")"
                local alias_target="$estate_staging/$alias_name"
                if [[ ! -f "$alias_target" ]]; then
                    lma_cli rekt-evidence stage --derived \
                        --source "$alias_cpy" --target "$alias_target" || true
                fi
            done < <(find "$preprocessed_dir/aliases" -maxdepth 1 \( -name "*.cpy" -o -name "*.CPY" -o -name "*.dcl" -o -name "*.DCL" \) -type f 2>/dev/null)
        fi

        # Stage the remaining preprocessed copybooks after real copybooks without overwriting them.
        #
        # Legacy placeholders must not satisfy missing dependencies on subsequent runs.
        if [[ -d "$preprocessed_dir" ]]; then
            while IFS= read -r stub_cpy; do
                if grep -qF "$REKT_STUB_MARKER" "$stub_cpy"; then
                    echo -e "  ${YELLOW}Ignoring generated placeholder; supply the genuine copybook: $stub_cpy${NC}"
                    continue
                fi
                local stub_name
                stub_name="$(basename "$stub_cpy")"
                local stub_target="$estate_staging/$stub_name"
                # Don't overwrite a real copybook that was already staged
                if [[ ! -f "$stub_target" ]]; then
                    lma_cli rekt-evidence stage --derived \
                        --source "$stub_cpy" --target "$stub_target" || true
                fi
            done < <(find "$preprocessed_dir" -maxdepth 1 \( -name "*.cpy" -o -name "*.CPY" -o -name "*.dcl" -o -name "*.DCL" \) -type f 2>/dev/null)
        fi

        # Collect the estate's COBOL programs while preserving their source-relative path.
        while IFS= read -r cblfile; do
            stage_program_file "$cblfile" || return 1
        done < <(find "$estate_dir" ${estate_find[@]+"${estate_find[@]}"} \( -name "*.cbl" -o -name "*.CBL" -o -name "*.cob" -o -name "*.COB" \) \
            ! -path "*/.rekt-staging/*" \
            ! -path "*/.preprocessed/*" \
            ! -path "*/.convert-*")
    done

    local _identical_dupes _unused_dupes
    _identical_dupes=$(grep -c '^copybook-duplicate-identical' <<< "$identity_check_output" || true)
    _unused_dupes=$(grep '^copybook-duplicate-unused' <<< "$identity_check_output" | cut -f2 | tr '\n' ' ' || true)
    if [[ "$_identical_dupes" -gt 0 ]]; then
        echo -e "  ${BLUE}ℹ️  ${_identical_dupes} copybook name(s) appear in several folders of one estate with the same text; one copy is staged.${NC}"
    fi
    if [[ -n "${_unused_dupes// /}" ]]; then
        echo -e "  ${BLUE}ℹ️  Copybooks that differ but share a name, and that no COPY or INCLUDE uses, so the parse never reads them:${NC}"
        echo -e "     ${_unused_dupes% }"
    fi

    local staged_cbl staged_cpy
    staged_cbl=$(find "$staging_base" -type f \( -name "*.cbl" -o -name "*.CBL" -o -name "*.cob" -o -name "*.COB" \) | wc -l | tr -d ' ')
    staged_cpy=$(find "$staging_base" -type f \( -name "*.cpy" -o -name "*.CPY" -o -name "*.dcl" -o -name "*.DCL" \) | wc -l | tr -d ' ')
    echo -e "  ${BLUE}Staged: ${staged_cbl} program(s), ${staged_cpy} copybook(s) → source/.rekt-staging/<estate>/${NC}"

    # Old evidence is preserved per source immediately before reparsing, never wiped
    # estate-wide. In particular, a failed run must not destroy unrelated artifacts.
    mkdir -p "$REPO_ROOT/output/rekt"
    if [[ -f "$REPO_ROOT/output/rekt/missing-copybooks.txt" ]]; then
        mv "$REPO_ROOT/output/rekt/missing-copybooks.txt" \
            "$REPO_ROOT/output/rekt/.work/missing-copybooks-$parser_run_identity.txt" || return 1
    fi

    # Report missing copybooks before parsing so reduced coverage is explicit.
    local missing_report="$REPO_ROOT/output/rekt/missing-copybooks.txt"
    mkdir -p "$REPO_ROOT/output/rekt"
    lma_cli doctor-report missing-copybook-report "$staging_base" "$missing_report" >/dev/null \
        || echo -e "${YELLOW}⚠️  Missing-copybook report failed; coverage below may be overstated.${NC}" >&2

    if [[ -s "$missing_report" ]]; then
        local miss_summary
        # Counts non-comment lines with any non-whitespace character, as str.strip() would.
        miss_summary=$(awk '!/^#/ && /[^ \t\v\f\r\034\035\036\037]/ { n++ } END { print n + 0 }' "$missing_report" 2>/dev/null || echo 0)
        if [[ "$miss_summary" -gt 0 ]]; then
            echo -e "  ${YELLOW}⚠️  Missing copybooks: ${miss_summary} unresolved COPY target(s)${NC}"
            # Show the first few inline for quick scanning
            local first_lines
            first_lines=$(grep -v '^#' "$missing_report" | head -5)
            while IFS= read -r line; do
                [[ -z "$line" ]] && continue
                echo -e "    ${YELLOW}↳ ${line}${NC}"
            done <<< "$first_lines"
            if [[ "$miss_summary" -gt 5 ]]; then
                echo -e "    ${YELLOW}↳ … and $((miss_summary - 5)) more — see output/rekt/missing-copybooks.txt${NC}"
            fi
            echo -e "    ${YELLOW}Provide these in source/ for full AST coverage; the scan will continue.${NC}"
        fi
    fi

    # Fall back through parser modes for dialect and source-format incompatibilities.
    local succeeded=0
    local failed=0
    local skipped=0 not_program_count=0
    local filtered_out=0
    local failed_files=""
    local degraded=0
    local degraded_files=""

    # Incremental scanning is opt-in to preserve full-scan behavior by default.
    local rekt_inc=false
    [[ "${_REKT_INCREMENTAL:-false}" == "true" ]] && rekt_inc=true
    # The scan cache does not know which parser wrote a cached program, so switching engines rescans.
    local output_engine=rekt engine_marker="$REPO_ROOT/output/rekt/.work/parser-engine" previous_engine
    [[ "$PARSER_ENGINE" == starforge ]] && output_engine=starforge
    previous_engine="$(cat "$engine_marker" 2>/dev/null || echo rekt)"
    if [[ "$rekt_inc" == "true" && "$previous_engine" != "$output_engine" ]]; then
        echo -e "  ${YELLOW}⚠️  output/rekt was parsed by $previous_engine; full scan with $output_engine.${NC}"
        rekt_inc=false
    fi
    if [[ "$rekt_inc" == "true" && -n "$duplicate_program_basenames" ]]; then
        echo -e "${RED}❌ _REKT_INCREMENTAL requires unique program basenames.${NC}"
        while IFS=$'\t' read -r issue basename path1 rest; do
            [[ "$issue" != "program-duplicate" ]] && continue
            echo -e "  ${RED}${basename}${NC}"
            local _path
            for _path in "$path1" $rest; do
                [[ -z "$_path" ]] && continue
                echo -e "    ${YELLOW}↳ ${_path}${NC}"
            done
        done <<< "$program_duplicates_output"
        echo -e "  ${YELLOW}Disable _REKT_INCREMENTAL or disambiguate these basenames before rerunning.${NC}"
        return 1
    fi

    declare rekt_skip_set=""
    local rekt_manifest=""
    # The outcome is measured for every program on every run. Recording it unconditionally is
    # what lets the portal report the fidelity the parser observed instead of inferring it
    # from which directories happen to exist.
    if command -v dotnet >/dev/null 2>&1 && [[ -f "$REPO_ROOT/CobolToQuarkusMigration.csproj" ]]; then
        rekt_manifest="$REPO_ROOT/output/rekt/.work/scan-manifest-$$.txt"
        : > "$rekt_manifest"
    fi
    if [[ "$rekt_inc" == "true" ]]; then
        if command -v dotnet >/dev/null 2>&1 && [[ -f "$REPO_ROOT/CobolToQuarkusMigration.csproj" ]]; then
            local rekt_db="${_REKT_SCAN_DB:-$REPO_ROOT/Data/rekt-scan.db}"
            local rekt_plan_file
            rekt_plan_file="$REPO_ROOT/output/rekt/.work/scan-plan-$$.txt"
            echo -e "  ${BLUE}Incremental REKT cache: planning…${NC}"
            # Plan each estate against its own staging; forward the filter so the planner
            # only considers targeted programs.
            local _plan_ok=true
            : > "$rekt_plan_file"
            for estate in "${rekt_estates[@]}"; do
                local -a _plan_programs_arg=()
                if [[ "$rekt_filter_active" == "true" ]]; then
                    local incremental_program_filter=""
                    while IFS= read -r filtered_program; do
                        [[ -z "$filtered_program" ]] && continue
                        local filtered_basename
                        filtered_basename="$(basename "$filtered_program")"
                        incremental_program_filter="${incremental_program_filter:+$incremental_program_filter,}$filtered_basename"
                    done < <(rekt_programs_in_estate "$rekt_filter_file" "$estate")
                    _plan_programs_arg=(--programs "$incremental_program_filter")
                fi
                if ! (cd "$REPO_ROOT" && dotnet run --project CobolToQuarkusMigration.csproj --no-build -- \
                        rekt-scan-cache plan "$staging_base/$estate" \
                        --db "$rekt_db" \
                        --verify-artifacts-in "$REPO_ROOT/output/rekt" \
                        ${_plan_programs_arg[@]+"${_plan_programs_arg[@]}"} \
                        >> "$rekt_plan_file" 2>/dev/null); then
                    _plan_ok=false
                    break
                fi
            done
            if [[ "$_plan_ok" == true ]]; then
                local _skip_count=0 _parse_count=0
                while IFS=$'\t' read -r action basename reason; do
                    [[ -z "$action" ]] && continue
                    if [[ "$action" == "skip" ]]; then
                        rekt_skip_set="$rekt_skip_set $basename"
                        _skip_count=$((_skip_count + 1))
                    else
                        _parse_count=$((_parse_count + 1))
                    fi
                done < "$rekt_plan_file"
                echo -e "  ${BLUE}Incremental plan: ${_parse_count} to parse, ${_skip_count} cached.${NC}"
            else
                echo -e "  ${YELLOW}⚠️  Incremental plan failed — falling back to full scan.${NC}"
                rekt_inc=false
            fi
            rm -f "$rekt_plan_file"
        else
            echo -e "  ${YELLOW}⚠️  _REKT_INCREMENTAL=true but dotnet/project not available — full scan.${NC}"
            rekt_inc=false
        fi
    fi

    # A program counts as fully parsed only when its AST and control flow were written.
    rekt_structure_written() {
        local report="$REPO_ROOT/output/rekt/${1}.report"
        lma_cli rekt-diagnostics structure "$report"
    }

    # One program: parse, dependency export and evidence. It records its outcome in
    # "$1.status" (and its scan-cache row in "$1.manifest") instead of shared counters,
    # so several can run as background jobs. A missing status file means a fatal error.
    rekt_parse_program() {
        local result="$1" cbl_file="$2"
        local fname
        fname=$(basename "$cbl_file")
        local estate_rel="${cbl_file#"$staging_base"/}"
        local rel_program="${estate_rel#*/}"
        local estate
        estate="$(rekt_estate_of "$rel_program")"
        local estate_staging="$staging_base/$estate"
        local generated_stubs_file="$estate_staging/.generated-stubs"
        local rel_log_path="${rel_program}.parse.log"
        local err_log="$REPO_ROOT/output/rekt/$rel_log_path"
        mkdir -p "$(dirname "$err_log")"
        native_activity_program "$rel_program" running
        local rel_output_dir="$REPO_ROOT/output/rekt/$(dirname "$rel_program")"
        mkdir -p "$rel_output_dir"
        lma_cli rekt-evidence quarantine \
            --output-root "$REPO_ROOT/output/rekt" --relative-path "$rel_program" || return 1
        : > "$err_log"
        local parse_outcome="Failed"
        local stub_warnings=""
        if [[ -s "$generated_stubs_file" ]]; then
            stub_warnings=$(lma_cli doctor-report stub-warnings "$cbl_file" "$generated_stubs_file")
        fi

        # Starforge has no fallback modes: it parsed the whole estate up front, recovering per statement.
        if starforge_place_report "$starforge_tree" "$rel_program" "$err_log" \
            && rekt_structure_written "$rel_program"; then
            parse_outcome="Full"
        fi

        # Dependency evidence is independent of structural success. Always export,
        # including recovered/raw/failed parses, and preserve the exporter diagnostics.
        local dep_ok=false
        starforge_export_dependencies "$rel_program" "$err_log" && dep_ok=true
        if [[ "$parse_outcome" == "Failed" ]]; then
            if [[ "$dep_ok" == true ]]; then
                parse_outcome="DepsOnly"
            else
                rekt_log_excerpt "$err_log"
            fi
        fi
        local dependency_warnings
        dependency_warnings=$(lma_cli doctor-report dependency-warnings "$REPO_ROOT/output/rekt/${rel_program}.report/dependency-evidence.json") || return 1
        if [[ -n "$dependency_warnings" ]]; then
            stub_warnings="${stub_warnings:+$stub_warnings|}$dependency_warnings"
        fi

        local diagnostic_path="$REPO_ROOT/output/rekt/${rel_program}.report/parse-diagnostics.json"
        if [[ -f "$diagnostic_path" ]]; then
            local missing_warnings
            missing_warnings=$(lma_cli rekt-diagnostics missing-copybooks "$diagnostic_path") || return 1
            if [[ -n "$missing_warnings" ]]; then
                stub_warnings="${stub_warnings:+$stub_warnings|}$missing_warnings"
                if [[ "$parse_outcome" == "Full" || "$parse_outcome" == "NoDialect" ]]; then
                    parse_outcome="Partial"
                fi
                echo -e "    ${YELLOW}↳ unresolved copybooks; recovered nodes are partial evidence${NC}"
            fi
        fi
        # Parser warnings do not change the outcome; they are shown so the source can be fixed.
        local warnings_path="$REPO_ROOT/output/rekt/${rel_program}.report/parse-warnings.json"
        if [[ -f "$warnings_path" ]]; then
            local parser_warnings
            parser_warnings=$(lma_cli rekt-diagnostics parser-warnings "$warnings_path") || return 1
            [[ -z "$parser_warnings" ]] || echo -e "    ${YELLOW}↳ parser warning: $parser_warnings${NC}"
        fi
        if [[ -n "$stub_warnings" ]]; then
            if [[ "$parse_outcome" == "Full" || "$parse_outcome" == "NoDialect" ]]; then
                parse_outcome="Partial"
            fi
            # The closure stage re-exports these with the caller's COMMAREA layout, so the
            # pass-1 gap list is noise; the closure pass prints the final outcome.
            if [[ "${rekt_commarea_pass:-false}" != true && "$stub_warnings" == *cics-commarea-closure-pending* ]]; then
                : > "$result.closure-pending"
                echo -e "    ${CYAN}↳ waiting for the caller's COMMAREA layout; re-checked in the COMMAREA closure stage${NC}"
            else
                echo -e "    ${YELLOW}↳ incomplete dependency evidence: $stub_warnings${NC}"
            fi
        fi
        [[ "$parse_outcome" == "Failed" ]] || rekt_parser_notes "$err_log"

        # Outcomes are merged in program order after all workers finish.
        if [[ -n "$rekt_manifest" ]]; then
            printf '%s\t%s\t%s\n' "$fname" "$parse_outcome" "$stub_warnings" > "$result.manifest" || return 1
        fi
        native_activity_program "$rel_program" "$parse_outcome"
        printf '%s\t%s\n' "$parse_outcome" "$rel_program" > "$result.status"
    }

    local parse_jobs="${REKT_PARSE_JOBS:-1}"
    if ! [[ "$parse_jobs" =~ ^[0-9]+$ ]] || (( parse_jobs < 1 || parse_jobs > 16 )); then
        echo -e "${RED}❌ REKT_PARSE_JOBS must be a whole number from 1 to 16 (got '$parse_jobs').${NC}"
        return 1
    fi
    local parse_results
    parse_results=$(mktemp -d "${TMPDIR:-/tmp}/rekt-parse.XXXXXX") || return 1
    local parse_index=0 parse_lock="$parse_results/.print"
    local -a parse_pids=() parse_queue=()
    local _REKT_STREAM_PROGRAM=false
    (( parse_jobs > 1 )) || _REKT_STREAM_PROGRAM=true

    # Decide what to parse first, so the counter and estimate know the total.
    while IFS= read -r cbl_file; do
        [[ -e "$cbl_file" ]] || continue
        local fname
        fname=$(basename "$cbl_file")
        local estate_rel="${cbl_file#"$staging_base"/}"
        local rel_program="${estate_rel#*/}"
        mkdir -p "$(dirname "$REPO_ROOT/output/rekt/${rel_program}.parse.log")"

        # Skip files outside the requested program filter.
        if [[ "$rekt_filter_active" == "true" ]] && ! grep -Fqx "$rel_program" "$rekt_filter_file"; then
            filtered_out=$((filtered_out + 1))
            continue
        fi

        # Honor the incremental planner's skip decision.
        if [[ "$rekt_inc" == "true" ]] && [[ " $rekt_skip_set " == *" $fname "* ]] \
            && lma_cli rekt-evidence validate \
                --source-root "$REPO_ROOT/source" --relative-path "$rel_program" --output-root "$REPO_ROOT/output/rekt"; then
            echo -e "  ${GREEN}⏭  cached${NC}  $rel_program"
            succeeded=$((succeeded + 1))
            skipped=$((skipped + 1))
            native_activity_program "$rel_program" cached
            continue
        fi
        parse_queue+=("$cbl_file")
    done < <(for estate in "${rekt_estates[@]}"; do
            find "$staging_base/$estate" \( -name .parser-input -o -name .dependency-input \) -prune -o -type f \( -name "*.cbl" -o -name "*.CBL" -o -name "*.cob" -o -name "*.COB" \) -print
        done | sort)

    local parse_total=${#parse_queue[@]} parse_progress="$parse_results/progress-parse"
    mkdir -p "$parse_progress"
    local starforge_tree="$REPO_ROOT/output/rekt/.work/starforge-$parser_run_identity"
    if (( parse_total > 0 )); then
        rekt_stage "Starforge parse (${#rekt_estates[@]} estate(s), in-process)"
        ensure_starforge_cli && run_starforge_emit "$starforge_tree" "${rekt_estates[@]}" || {
            rm -rf "$parse_results" "$starforge_tree"
            return 1
        }
        local not_programs
        not_programs="$(starforge_not_programs "$starforge_tree" "${rekt_estates[@]}")"
        if [[ -n "$not_programs" ]]; then
            local -a still_programs=()
            for cbl_file in "${parse_queue[@]}"; do
                local estate_rel="${cbl_file#"$staging_base"/}"
                local rel_program="${estate_rel#*/}"
                if grep -Fxq -- "$(starforge_display_path "$rel_program")" <<< "$not_programs"; then
                    echo -e "  ${BLUE}⏭  not a program (taught rule)${NC}  $rel_program"
                    native_activity_program "$rel_program" NotProgram
                    not_program_count=$((not_program_count + 1))
                else
                    still_programs+=("$cbl_file")
                fi
            done
            parse_queue=(${still_programs[@]+"${still_programs[@]}"})
            parse_total=${#parse_queue[@]}
        fi
    fi
    if (( parse_jobs > 1 )); then
        rekt_stage "Parse programs ($parse_total, up to $parse_jobs at once — REKT_PARSE_JOBS)"
    else
        rekt_stage "Parse programs ($parse_total)"
    fi
    local result
    for cbl_file in ${parse_queue[@]+"${parse_queue[@]}"}; do
        local estate_rel="${cbl_file#"$staging_base"/}"
        local rel_program="${estate_rel#*/}"
        parse_index=$((parse_index + 1))
        result="$parse_results/$(printf '%06d' "$parse_index")"
        if (( parse_jobs == 1 )); then
            rekt_parse_start_line "$rel_program" "$parse_progress" "$result" "$parse_lock"
            if ! rekt_parse_job "$result" "$cbl_file" "$rel_program" "$parse_progress" "$parse_total" "$parse_lock"; then
                rm -rf "$parse_results"
                return 1
            fi
            continue
        fi
        # bash 3.2 has no `wait -n`; poll for a free slot instead.
        while [[ $(jobs -rp | wc -l) -ge $parse_jobs ]]; do
            sleep 1
        done
        rekt_parse_start_line "$rel_program" "$parse_progress" "$result" "$parse_lock"
        rekt_parse_job "$result" "$cbl_file" "$rel_program" "$parse_progress" "$parse_total" "$parse_lock" &
        parse_pids+=("$!")
    done
    local parse_pid
    for parse_pid in ${parse_pids[@]+"${parse_pids[@]}"}; do
        wait "$parse_pid" || true
    done

    # Pass 2: XCTL targets carried in a COMMAREA slot need every program's slot writes. Build the
    # estate closure from pass-1 exports, then re-export the programs that asked for it (or used an older one).
    local estate closure_result closure_program closure_file closure_pending
    local -a closure_pids=()
    for estate in "${rekt_estates[@]}"; do
        lma_cli rekt-evidence commarea-closure \
            --source-root "$REPO_ROOT/source" --output-root "$REPO_ROOT/output/rekt" --estate "$(rekt_estate_name "$estate")" || {
            echo -e "${RED}❌ COMMAREA closure failed for estate '$estate'.${NC}" >&2
            return 1
        }
    done
    closure_pending=$(lma_cli doctor-report commarea-pending "$parse_results" "$REPO_ROOT/output/rekt")
    if [[ -n "$closure_pending" ]]; then
        local closure_total closure_progress="$parse_results/progress-closure"
        closure_total=$(printf '%s\n' "$closure_pending" | wc -l | tr -d ' ')
        mkdir -p "$closure_progress"
        rekt_stage "COMMAREA closure: re-export $closure_total program(s) that pass data through COMMAREA"
    fi
    rekt_commarea_pass=true
    while IFS=$'\t' read -r closure_result closure_program; do
        [[ -n "$closure_program" ]] || continue
        closure_file="$staging_base/$(rekt_estate_of "$closure_program")/$closure_program"
        if (( parse_jobs == 1 )); then
            rekt_parse_start_line "$closure_program" "$closure_progress" "$closure_result" "$parse_lock"
            rekt_parse_job "$closure_result" "$closure_file" "$closure_program" "$closure_progress" "$closure_total" "$parse_lock" \
                || { rm -rf "$parse_results"; return 1; }
            continue
        fi
        while [[ $(jobs -rp | wc -l) -ge $parse_jobs ]]; do
            sleep 1
        done
        rekt_parse_start_line "$closure_program" "$closure_progress" "$closure_result" "$parse_lock"
        rekt_parse_job "$closure_result" "$closure_file" "$closure_program" "$closure_progress" "$closure_total" "$parse_lock" &
        closure_pids+=("$!")
    done <<< "$closure_pending"
    for parse_pid in ${closure_pids[@]+"${closure_pids[@]}"}; do
        wait "$parse_pid" || true
    done
    rekt_stage "Record outcomes and program facts"
    rekt_commarea_pass=false

    local parse_fatal=false parse_i parse_status_outcome parse_status_program
    for (( parse_i = 1; parse_i <= parse_index; parse_i++ )); do
        result="$parse_results/$(printf '%06d' "$parse_i")"
        if [[ ! -f "$result.status" ]]; then
            parse_fatal=true
            continue
        fi
        IFS=$'\t' read -r parse_status_outcome parse_status_program < "$result.status"
        if [[ "$parse_status_outcome" == "Failed" ]]; then
            failed=$((failed + 1))
            failed_files="${failed_files} ${parse_status_program}"
        else
            succeeded=$((succeeded + 1))
        fi
        case "$parse_status_outcome" in
            Partial|DepsOnly|RawAst)
                degraded=$((degraded + 1))
                degraded_files="${degraded_files} ${parse_status_program}(${parse_status_outcome})"
                ;;
        esac
        if [[ -n "$rekt_manifest" && -f "$result.manifest" ]]; then
            cat "$result.manifest" >> "${rekt_manifest%.txt}-$(rekt_estate_of "$parse_status_program").txt"
        fi
    done
    rm -rf "$parse_results"
    if [[ "$parse_fatal" == true ]]; then
        echo -e "${RED}❌ A program parse stopped with an internal error; see the output above.${NC}"
        return 1
    fi
    for estate in "${rekt_estates[@]}"; do
        rm -rf "$staging_base/$estate/.parser-input" "$staging_base/$estate/.dependency-input"
    done
    rm -rf "$starforge_tree"
    mkdir -p "$(dirname "$engine_marker")" && printf '%s\n' "$output_engine" > "$engine_marker"

    # Persist outcomes with one dotnet invocation per estate, against that estate's staging.
    if [[ -n "$rekt_manifest" ]]; then
        local rekt_db="${_REKT_SCAN_DB:-$REPO_ROOT/Data/rekt-scan.db}"
        local record_ok=true recorded_any=false estate_manifest
        for estate in "${rekt_estates[@]}"; do
            estate_manifest="${rekt_manifest%.txt}-$estate.txt"
            [[ -s "$estate_manifest" ]] || continue
            recorded_any=true
            # The cache is keyed by basename, so duplicates would overwrite each other. The portal
            # already refuses to trust an entry whose basename is ambiguous, so recording is safe.
            (cd "$REPO_ROOT" && dotnet run --project CobolToQuarkusMigration.csproj --no-build -- \
                    rekt-scan-cache record-batch "$estate_manifest" \
                    --staging-dir "$staging_base/$estate" \
                    --db "$rekt_db" >/dev/null 2>&1) || record_ok=false
            rm -f "$estate_manifest"
        done
        if [[ "$recorded_any" == true && "$record_ok" == true ]]; then
            echo -e "  ${GREEN}✅ Parse outcomes recorded to $(basename "$rekt_db")${NC}"
        elif [[ "$recorded_any" == true ]]; then
            echo -e "  ${YELLOW}⚠️  Could not record parse outcomes; fidelity falls back to artifacts.${NC}"
        fi
        rm -f "$rekt_manifest"
    fi

    # Extract facts while staged source bytes remain available; dependency discovery reads them,
    # so this is on unless _PROGRAM_FACTS=false. Failures are non-fatal.
    if [[ "${_PROGRAM_FACTS:-true}" == "true" && "$succeeded" -gt 0 ]]; then
        if command -v dotnet >/dev/null 2>&1 && [[ -f "$REPO_ROOT/CobolToQuarkusMigration.csproj" ]]; then
            local pf_db="${_REKT_SCAN_DB:-$REPO_ROOT/Data/rekt-scan.db}"
            echo -e "  ${BLUE}Extracting program-facts.json …${NC}"
            local pf_command=(dotnet run --project CobolToQuarkusMigration.csproj --no-build --)
            if [[ -n "${MIGRATION_CLI_ASSEMBLY:-}" ]]; then
                pf_command=(dotnet "$MIGRATION_CLI_ASSEMBLY")
            fi
            local pf_ok=true
            for estate in "${rekt_estates[@]}"; do
                local -a pf_extract_args=(
                    program-facts extract "$staging_base/$estate"
                    --rekt-dir "$REPO_ROOT/output/rekt"
                    --output-dir "$REPO_ROOT/output/rekt"
                    --repo-root "$REPO_ROOT"
                )
                # Forward the scan-cache DB only when it exists; the extractor
                # uses it for confidence inference but treats it as optional.
                [[ -f "$pf_db" ]] && pf_extract_args+=(--scan-cache-db "$pf_db")
                # Limit fact extraction to programs included in partial runs.
                if [[ "$rekt_filter_active" == "true" ]]; then
                    local estate_programs
                    estate_programs=$(rekt_programs_in_estate "$rekt_filter_file" "$estate" | paste -sd, -)
                    [[ -n "$estate_programs" ]] || continue
                    pf_extract_args+=(--programs "$estate_programs")
                fi
                (cd "$REPO_ROOT" && "${pf_command[@]}" \
                        "${pf_extract_args[@]}" 2>/dev/null) || pf_ok=false
            done
            if [[ "$pf_ok" != true ]]; then
                echo -e "  ${YELLOW}⚠️  program-facts extract failed — facts not refreshed (this run continues uncached for facts).${NC}"
            fi

            # Prune orphans only when explicitly requested. Orphans are judged against every
            # program in source/, so facts of estates not scanned in this run are kept.
            if [[ "${_PROGRAM_FACTS_PRUNE_ORPHANS:-false}" == "true" ]]; then
                (cd "$REPO_ROOT" && "${pf_command[@]}" \
                        program-facts prune-orphans "$REPO_ROOT/output/rekt" \
                        --staging-dir "$REPO_ROOT/source" 2>/dev/null) || true
            fi
        else
            echo -e "  ${YELLOW}⚠️  dotnet/project not available — program facts not extracted.${NC}"
        fi
    fi

    # Clean up staging dir — it lives inside source/ which is gitignored
    rm -rf "$staging_base"
    rm -f "$shadowed_copybooks_file" ${rekt_filter_file:+"$rekt_filter_file"}

    if (( succeeded > 0 )); then
        lma_cli rekt-evidence readiness-snapshot \
            --repo-root "$REPO_ROOT" \
            --source-root "$REPO_ROOT/source" \
            --output-root "$REPO_ROOT/output/rekt" || true
    fi

    rekt_stage "JCL scan"
    scan_rekt_jcl || { rm -f "$rekt_programs_file"; return 1; }
    rekt_stage_end

    rm -f "$rekt_programs_file"

    echo -e "\n${GREEN}  Parsed: $succeeded succeeded ($skipped from cache), $failed failed${NC}"
    if (( not_program_count > 0 )); then
        echo -e "  ${BLUE}Not programs (taught rule, not parsed): $not_program_count${NC}"
    fi
    if [[ "$rekt_filter_active" == "true" && "$filtered_out" -gt 0 ]]; then
        echo -e "  ${BLUE}Filter active: $filtered_out program(s) outside _REKT_PROGRAM_FILTER were skipped.${NC}"
    fi
    local miss_count=0
    if [[ -s "$missing_report" ]]; then
        miss_count=$(grep -v '^#' "$missing_report" | grep -c . || true)
    fi
    local teach_report=""
    mkdir -p "$REPO_ROOT/output/rekt/.work"
    printf '%s\n' "$degraded" > "$REPO_ROOT/output/rekt/.work/degraded-count.txt"
    if [[ "$PARSER_ENGINE" == starforge ]]; then
        if (( degraded > 0 || failed > 0 || filtered_out > 0 )); then
            teach_report="$(run_teach_parser report 2>/dev/null || true)"
        else
            teach_report="It read every place in every program."
        fi
        [[ -z "$teach_report" ]] || printf '%s\n' "$teach_report" > "$REPO_ROOT/output/rekt/.work/teach-report.txt"
    fi
    # Every program writes a parse log, so count this run's outcomes rather than log files.
    if [[ "$degraded" -gt 0 ]]; then
        echo -e "${YELLOW}  ⚠️  ${degraded} program(s) parsed with reduced fidelity (partial / dependencies-only / raw AST):${NC}"
        echo -e "${YELLOW}     ${degraded_files}${NC}"
        if grep -q '^Places it could not read' <<< "$teach_report"; then
            echo -e "${YELLOW}      Starforge could not read some COBOL syntax — teach it with: ./doctor.sh teach-parser${NC}"
        elif grep -q '^It read every place in every program\.' <<< "$teach_report"; then
            echo -e "${YELLOW}      Starforge read all COBOL syntax (./doctor.sh teach-parser has nothing to teach).${NC}"
            if (( miss_count > 0 )); then
                echo -e "${YELLOW}      Add missing copybooks in output/rekt/missing-copybooks.txt to source/ and rerun ./doctor.sh rekt-full,${NC}"
                echo -e "${YELLOW}      or inspect dependency follow-ups in ./doctor.sh portal (./doctor.sh convert-only --dry-run).${NC}"
            else
                echo -e "${YELLOW}      Reduced fidelity comes from unmapped runtime/platform dependencies — inspect in ./doctor.sh portal${NC}"
                echo -e "${YELLOW}      or ./doctor.sh convert-only --dry-run (assisted mode wraps known platform gaps as explicit assumptions).${NC}"
            fi
        else
            echo -e "${YELLOW}      These usually mean missing copybooks, unmapped runtime dependencies, or unread syntax (./doctor.sh teach-parser).${NC}"
        fi
        echo -e "${YELLOW}      Inspect: output/rekt/<program>.parse.log${NC}"
    fi
    if (( miss_count > 0 )); then
        echo -e "${YELLOW}  ⚠️  ${miss_count} missing copybook(s) — see output/rekt/missing-copybooks.txt${NC}"
    fi
    if [[ -n "$failed_files" ]]; then
        echo -e "${YELLOW}  Failed files:${failed_files}${NC}"
        echo -e "${YELLOW}  These may use IMS/DL/I EXEC DLI, non-standard column formats,${NC}"
        echo -e "${YELLOW}  or reference missing copybooks. Check with: grep 'EXEC DLI' source/<file>${NC}"
    fi
    echo -e "${BLUE}  Output: output/rekt/${NC}"
}

validate_rekt_jcl_source() {
    local jcl_dir
    jcl_dir="$(jcl_source_dir)" || return 1
    if [[ ! -d "$jcl_dir" ]]; then
        echo -e "${RED}❌ JCL source directory not found: $jcl_dir${NC}"
        return 1
    fi
    if [[ -z "$(find -L "$jcl_dir" -type f -iname '*.jcl' -print -quit 2>/dev/null)" ]]; then
        if [[ -n "$(resolve_runtime_setting JCL_SOURCE_FOLDER '')" ]]; then
            echo -e "${RED}❌ No .jcl files found in configured JCL_SOURCE_FOLDER: $jcl_dir${NC}"
            return 1
        fi
    fi
}

scan_rekt_jcl() {
    native_activity_stage "Native JCL scan" || return 1
    validate_rekt_jcl_source || return 1
    local jcl_dir allow_empty=()
    jcl_dir="$(jcl_source_dir)" || return 1
    if [[ -z "$(resolve_runtime_setting JCL_SOURCE_FOLDER '')" ]] && \
        [[ -z "$(find -L "$jcl_dir" -type f -iname '*.jcl' -print -quit 2>/dev/null)" ]]; then
        allow_empty=(--allow-empty)
    fi
    mkdir -p "$REPO_ROOT/output/rekt" || return 1
    : > "$REPO_ROOT/output/rekt/.jcl-scan-failed" || return 1
    echo -e "${BLUE}  Parsing JCL from ${jcl_dir#"$REPO_ROOT"/} → output/rekt/${NC}"
    local cli_command=("${DOTNET_CMD:-dotnet}" run --project CobolToQuarkusMigration.csproj --)
    if [[ -n "${MIGRATION_CLI_ASSEMBLY:-}" ]]; then
        cli_command=("${DOTNET_CMD:-dotnet}" "$MIGRATION_CLI_ASSEMBLY")
    fi
    if ! (cd "$REPO_ROOT" && "${cli_command[@]}" \
            jcl-facts "$jcl_dir" --output-dir "$REPO_ROOT/output/rekt" "${allow_empty[@]}"); then
        echo -e "${RED}❌ JCL scan failed; ingestion was not started.${NC}"
        return 1
    fi
    rm -f "$REPO_ROOT/output/rekt/.jcl-scan-failed"
}

run_rekt_ingest() {
    if [[ -n "${_REKT_ACTIVITY_PATH:-}" ]]; then
        native_activity_stage "Native graph ingestion" || return 1
        run_rekt_ingest_impl
    else
        run_native_activity rekt-ingest "Native graph ingestion" run_rekt_ingest_impl
    fi
}

run_rekt_ingest_impl() {
    echo -e "${CYAN}╔══════════════════════════════════════════════════════════════╗${NC}"
    echo -e "${CYAN}║   Graph Ingest: Load into Neo4j                             ║${NC}"
    echo -e "${CYAN}╚══════════════════════════════════════════════════════════════╝${NC}"

    if [[ -f "$REPO_ROOT/output/rekt/.jcl-scan-failed" ]]; then
        echo -e "${RED}❌ JCL refresh did not complete; rerun rekt-parse before ingestion.${NC}"
        return 1
    fi
    rekt_stage "Graph ingest"
    detect_docker_api_version
    ensure_neo4j_container || return 1

    local db_path
    db_path="$(get_migration_db_path)"
    local sqlite_args=()
    if [[ -f "$db_path" ]]; then
        echo -e "${BLUE}  SQLite DB found: $db_path — will migrate existing data${NC}"
        sqlite_args=(--sqlite-db "$db_path")
    fi

    # Use date-based run ID (YYYYMMDDhhmm) — readable and unique per minute
    local run_id
    run_id=$(date +%Y%m%d%H%M)
    echo -e "${BLUE}  Scan Run ID: ${GREEN}${run_id}${NC}"

    echo -e "${BLUE}  Ingesting into $NEO4J_CONTAINER (bolt://localhost:$NEO4J_BOLT_PORT)${NC}"

    ensure_lma_cli || return 1
    if ! (cd "$REPO_ROOT" && lma_cli graph-ingest \
        --source-dir "$REPO_ROOT/source" \
        --rekt-output "$REPO_ROOT/output/rekt" \
        --run-id "$run_id" \
        "${sqlite_args[@]}"); then
        echo -e "\n${RED}❌ Ingest failed — the graph was not updated.${NC}"
        return 1
    fi

    # An ingest that exits clean having written nothing is indistinguishable from success
    # at the console, and the portal then reports an empty estate as a finding.
    local ingested
    ingested=$(container_exec "$NEO4J_CONTAINER" cypher-shell -u neo4j \
        -p "$NEO4J_PASSWORD" --format plain \
        "MATCH (n) WHERE n.runId = $run_id RETURN count(n)" 2>/dev/null | tail -1 | tr -d '[:space:]')

    if [[ -z "$ingested" || "$ingested" == "0" ]]; then
        echo -e "\n${RED}❌ Ingest reported success but run ${run_id} has no nodes in the graph.${NC}"
        echo -e "${YELLOW}  Check that output/rekt contains parsed artifacts:${NC}  ./doctor.sh rekt-status"
        return 1
    fi

    # Node count alone passes on the CobolFile rows the scan always writes, so compare against
    # the artifacts on disk: reports present with no AST ingested means the run lost its output.
    local report_dirs
    report_dirs=$(find "$REPO_ROOT/output/rekt" -name '*.report' -type d 2>/dev/null | wc -l | tr -d ' ')
    if [[ "$report_dirs" -gt 0 && -n "$(find "$REPO_ROOT/source" -type f \( -iname '*.cbl' -o -iname '*.cob' \) -print -quit)" ]]; then
        local ast_files
        ast_files=$(container_exec "$NEO4J_CONTAINER" cypher-shell -u neo4j \
            -p "$NEO4J_PASSWORD" --format plain \
            "MATCH (:CobolFile {runId: $run_id})-[:HAS_AST]->() RETURN count(*)" \
            2>/dev/null | tail -1 | tr -d '[:space:]')
        if [[ -z "$ast_files" || "$ast_files" == "0" ]]; then
            echo -e "\n${RED}❌ ${report_dirs} report director(ies) on disk but no AST reached the graph.${NC}"
            if grep -q '^Places it could not read' "$REPO_ROOT/output/rekt/.work/teach-report.txt" 2>/dev/null; then
                echo -e "${YELLOW}  Starforge could not read some files — teach it first:${NC}  ./doctor.sh teach-parser && ./doctor.sh rekt-full"
            fi
            echo -e "${YELLOW}  Clear stale staging and re-parse:${NC}  rm -rf source/.rekt-staging && ./doctor.sh rekt-full"
            return 1
        fi
        echo -e "  ${GREEN}✅ ${ast_files} program AST(s) linked in the graph${NC}"
    fi
    echo -e "  ${GREEN}✅ ${ingested} node(s) ingested for run ${run_id}${NC}"
    rekt_stage_end

    echo -e "\n${GREEN}  Neo4j Browser: http://localhost:$NEO4J_HTTP_PORT${NC}"
    echo -e "${GREEN}  Connection URL: neo4j://localhost:$NEO4J_BOLT_PORT${NC}"
    echo -e "${GREEN}  Scan Run ID: ${run_id}${NC}"
}

rekt_full_next_steps() {
    local teach_file="$REPO_ROOT/output/rekt/.work/teach-report.txt"
    local degraded_file="$REPO_ROOT/output/rekt/.work/degraded-count.txt"
    local missing_report="$REPO_ROOT/output/rekt/missing-copybooks.txt"
    local unread_line="" degraded_count=0 miss_count=0
    [[ ! -f "$teach_file" ]] || unread_line="$(grep '^Places it could not read:' "$teach_file" 2>/dev/null || true)"
    [[ ! -f "$degraded_file" ]] || degraded_count="$(tr -d '[:space:]' < "$degraded_file")"
    degraded_count="${degraded_count:-0}"
    [[ ! -s "$missing_report" ]] || miss_count="$(grep -v '^#' "$missing_report" | grep -c . || true)"
    if [[ -n "$unread_line" ]]; then
        echo -e "${YELLOW}  Next: Starforge still has unread code (${unread_line%.}).${NC}"
        echo -e "${YELLOW}    1) Teach your site dialect and refresh the graph: ./doctor.sh teach-parser && ./doctor.sh rekt-full${NC}"
        echo -e "${YELLOW}    2) Then run ./doctor.sh reverse-eng (business logic only) or ./doctor.sh run (full migration)${NC}"
    elif (( miss_count > 0 )); then
        echo -e "${YELLOW}  Next: ${miss_count} missing copybook(s) in output/rekt/missing-copybooks.txt (all COBOL syntax was read).${NC}"
        echo -e "${YELLOW}    1) Add them under source/ and rerun ./doctor.sh rekt-full, or preview assisted conversion: ./doctor.sh convert-only --dry-run${NC}"
        echo -e "${YELLOW}    2) Create a run with ./doctor.sh reverse-eng (business logic only) or ./doctor.sh run (full migration)${NC}"
    elif (( degraded_count > 0 )) && grep -q '^It read every place in every program\.' "$teach_file" 2>/dev/null; then
        echo -e "${YELLOW}  Next: ${degraded_count} program(s) have unmapped runtime/platform dependencies (all COBOL syntax was read).${NC}"
        echo -e "${YELLOW}    Preview assisted conversion with ./doctor.sh convert-only --dry-run, or create a run with${NC}"
        echo -e "${YELLOW}      ./doctor.sh reverse-eng   (business logic only)  or  ./doctor.sh run   (full migration)${NC}"
    else
        echo -e "${YELLOW}  Next: the portal needs a migration run. Create one with${NC}"
        echo -e "${YELLOW}    ./doctor.sh reverse-eng   (business logic only)  or  ./doctor.sh run   (full migration)${NC}"
    fi
}

run_rekt_full() {
    run_native_activity rekt-full "Native parsing" run_rekt_full_impl
}

run_rekt_full_impl() {
    echo -e "${CYAN}╔══════════════════════════════════════════════════════════════╗${NC}"
    echo -e "${CYAN}║   Cobol-REKT Full Pipeline: Parse → Ingest                ║${NC}"
    echo -e "${CYAN}╚══════════════════════════════════════════════════════════════╝${NC}"

    run_rekt_parse || return 1
    starforge_offer_teach rekt_parse teach rekt-full || return $?
    run_rekt_ingest || return 1

    echo -e "\n${GREEN}✅ rekt pipeline complete.${NC}"
    echo -e "${BLUE}  Neo4j Browser: http://localhost:$NEO4J_HTTP_PORT${NC}"
    echo -e "${BLUE}  Connection URL: neo4j://localhost:$NEO4J_BOLT_PORT${NC}"
    rekt_full_next_steps
}

run_rekt_status() {
    echo -e "${CYAN}╔══════════════════════════════════════════════════════════════╗${NC}"
    echo -e "${CYAN}║   Parse and graph status                                    ║${NC}"
    echo -e "${CYAN}╚══════════════════════════════════════════════════════════════╝${NC}"

    # Check containers
    local containers=("$NEO4J_CONTAINER")
    for c in "${containers[@]}"; do
        local state
        state=$(docker inspect --format='{{.State.Status}}' "$c" 2>/dev/null || echo "not found")
        if [[ "$state" == "running" ]]; then
            echo -e "  ${GREEN}✅ $c: running${NC}"
        else
            echo -e "  ${RED}❌ $c: $state${NC}"
        fi
    done

    # Neo4j node count
    if container_exec "$NEO4J_CONTAINER" sh -c \
        'cypher-shell -u neo4j -p "$HEALTHCHECK_PASSWORD" "MATCH (n) RETURN count(n) AS nodes"' \
        2>/dev/null | grep -q "[0-9]"; then
        local node_count
        node_count=$(container_exec "$NEO4J_CONTAINER" sh -c \
            'cypher-shell -u neo4j -p "$HEALTHCHECK_PASSWORD" "MATCH (n) RETURN count(n) AS nodes"' \
            2>/dev/null | tail -1 | tr -d ' "')
        local rel_count
        rel_count=$(container_exec "$NEO4J_CONTAINER" sh -c \
            'cypher-shell -u neo4j -p "$HEALTHCHECK_PASSWORD" "MATCH ()-[r]->() RETURN count(r) AS rels"' \
            2>/dev/null | tail -1 | tr -d ' "')
        echo -e "\n  ${BLUE}Graph: ${node_count} nodes, ${rel_count} relationships${NC}"
    fi

    # rekt output files
    local json_count
    json_count=$(find "$REPO_ROOT/output/rekt" -name "*.json" 2>/dev/null | wc -l | tr -d ' ')
    echo -e "  ${BLUE}Parse output: ${json_count} JSON files in output/rekt/${NC}"

    echo -e "\n  ${BLUE}Ports:${NC}"
    echo -e "    Neo4j: http://localhost:$NEO4J_HTTP_PORT (bolt://localhost:$NEO4J_BOLT_PORT)"
}

# Each conversion writes to a folder named for when it ran. Writing every run to
# output/<lang> meant a second run silently overwrote the first: two runs could not be
# compared, a demo could not be kept, and a partial re-run left the previous run's files
# beside the new ones with nothing to say which was which. Readers treat output/<lang> as
# the stable root and resolve the newest run beneath it, so nothing needs the stamp.
export_run_output_folder() {
    local stamp
    stamp="$(date +%Y%m%d-%H%M%S)"
    if [[ "$TARGET_LANGUAGE" == "Java" ]]; then
        export JAVA_OUTPUT_FOLDER="output/java/$stamp"
        echo -e "  ${CYAN}Run output: $JAVA_OUTPUT_FOLDER${NC}"
    else
        export CSHARP_OUTPUT_FOLDER="output/csharp/$stamp"
        echo -e "  ${CYAN}Run output: $CSHARP_OUTPUT_FOLDER${NC}"
    fi
}

# Stale files from an earlier run are counted by the parity report as though this run
# produced them, which inflates coverage.
clean_output_if_requested() {
    if [[ "$CLEAN_OUTPUT" != "true" ]]; then
        return 0
    fi
    local target_dir="$REPO_ROOT/output/${1:-java}"
    if [[ -d "$target_dir" ]]; then
        echo -e "${YELLOW}🧹 Clearing $target_dir before conversion${NC}"
        find "$target_dir" -mindepth 1 -delete 2>/dev/null || true
    fi
}

# Every conversion entry point runs this: refuse to start beside another run, honour
# --dry-run, and clear output when asked.
conversion_preflight() {
    guard_concurrent_run || exit 1
    if [[ "$DRY_RUN" == "true" ]]; then
        show_dry_run
        exit 0
    fi
    local lang_dir="java"
    [[ "${TARGET_LANGUAGE:-Java}" == "CSharp" ]] && lang_dir="csharp"
    clean_output_if_requested "$lang_dir"
}

# ── Program selection ───────────────────────────────────────────────────────
#
# Scopes a conversion to chosen programs. The selection narrows which programs are
# converted; it does not narrow what the conversion can see, because copybooks are
# always retained by the CLI. Nothing is copied to a staging folder: the source root
# stays put, so report, parity and output paths mean the same thing in a scoped run
# as in a full one.

SELECTED_PROGRAMS=()
SELECTED_JOBS=()
PROGRAM_ARGS=()
CONVERSION_SOURCE_OVERRIDE=""
INCLUDE_CALLEES=false
DRY_RUN=false
CLEAN_OUTPUT=false

portal_base() { echo "http://localhost:${DEFAULT_MCP_PORT}"; }

# Reachability is not enough: the portal serves its SPA fallback with HTTP 200 for
# routes it does not know, so an older build answers this URL with HTML. Checking the
# content type distinguishes "portal is down" from "portal predates this endpoint",
# which need different fixes.
portal_is_up() {
    local ctype
    ctype=$(curl -s -o /dev/null --max-time 3 -w '%{content_type}' \
        "$(portal_base)/api/modernization/programs" 2>/dev/null)
    [[ "$ctype" == application/json* ]]
}

portal_reachable() {
    curl -s -o /dev/null --max-time 3 "$(portal_base)/" 2>/dev/null
}

# The estate lives behind the portal API, which is the same source the dashboard
# reads. Asking it keeps one definition of "which programs exist" rather than a
# second one written in bash that can drift from it.
require_portal_for_selection() {
    if portal_is_up; then
        return 0
    fi
    if portal_reachable; then
        echo -e "${YELLOW}⚠️  The portal is running but does not serve the program list.${NC}"
        echo -e "   It is an older build. Restart it from this checkout:"
        echo -e "   ${GREEN}./doctor.sh portal${NC}"
    else
        echo -e "${YELLOW}⚠️  The portal is not running, so program data is unavailable.${NC}"
        echo -e "   Start it with ${GREEN}./doctor.sh portal${NC} in another terminal, then retry."
    fi
    return 1
}

# Expands the selection to every program reachable by CALL. Without this a converted
# program can call something that was never converted.
expand_callees() {
    ensure_lma_cli || return 1
    local expanded_file
    expanded_file="$(mktemp)"
    printf '%s\n' "${SELECTED_PROGRAMS[@]}" > "$expanded_file"

    local identity
    for identity in "${SELECTED_PROGRAMS[@]}"; do
        # A failed closure read would silently convert callers without their callees.
        curl -s --max-time 10 "$(portal_base)/api/modernization/program/${identity}" \
            | lma_cli doctor-report call-closure >> "$expanded_file" || {
            echo -e "${RED}❌ Could not read the call closure of $identity.${NC}" >&2
            rm -f "$expanded_file"
            return 1
        }
    done

    local before=${#SELECTED_PROGRAMS[@]}
    SELECTED_PROGRAMS=()
    while IFS= read -r line; do
        [[ -n "$line" ]] && SELECTED_PROGRAMS+=("$line")
    done < <(sort -u "$expanded_file")
    rm -f "$expanded_file"

    local added=$((${#SELECTED_PROGRAMS[@]} - before))
    if [[ $added -gt 0 ]]; then
        echo -e "  ${BLUE}Call closure added $added program(s).${NC}"
    else
        echo -e "  ${BLUE}Call closure added nothing: the selection calls no other program in this estate.${NC}"
    fi
}

# A selected name that matches no source file converts fewer programs than asked for,
# which looks exactly like a run that succeeded. Checked before any model is called.
validate_selection() {
    local unmatched=()
    local source_dir
    source_dir="$(conversion_source_dir)" || return 1
    local identity
    for identity in "${SELECTED_PROGRAMS[@]}"; do
        if [[ -z "$(find -L "$source_dir" -path "*${identity}" -print -quit 2>/dev/null)" ]] \
           && [[ -z "$(find -L "$source_dir" -name "${identity}" -print -quit 2>/dev/null)" ]] \
           && [[ -z "$(find -L "$source_dir" -name "${identity}.*" -print -quit 2>/dev/null)" ]]; then
            unmatched+=("$identity")
        fi
    done

    if [[ ${#unmatched[@]} -gt 0 ]]; then
        echo -e "${RED}❌ No source file matches:${NC}"
        printf '   %s\n' "${unmatched[@]}"
        echo -e "   Run ${GREEN}./doctor.sh programs${NC} to see what is convertible."
        return 1
    fi
    return 0
}

# ── Estate graph ────────────────────────────────────────────────────────────

# Clusters and waves from the source alone; with a cluster id, that cluster's slice and the command
# that converts it.
# Read-only acceptance of the running portal's AI Loop; see docs/estate-mission-control.md.
run_verify_ai_loop() {
    ensure_lma_cli || return 1
    lma_cli ai-loop-check --url "http://localhost:${DEFAULT_MCP_PORT}" --repo-root "$REPO_ROOT" "$@"
}

run_estate_graph() {
    local cluster="${1:-}"
    local src
    src="$(conversion_source_dir)" || return 1
    local jcl_dir
    jcl_dir="$(jcl_source_dir)"
    if [[ ! -d "$src" ]]; then
        echo -e "${YELLOW}⚠️  No source folder at $src.${NC}"
        return 1
    fi

    # Build once, quietly: dotnet run would print restore warnings onto the JSON on stdout.
    if ! (cd "$REPO_ROOT" && "$DOTNET_CMD" build CobolToQuarkusMigration.csproj -v q -nologo >/dev/null 2>&1); then
        echo -e "${RED}❌ Build failed. Run: dotnet build CobolToQuarkusMigration.csproj${NC}"
        return 1
    fi

    local args=(estate-graph "$src" --output "$REPO_ROOT/output/estate/estate-graph.json")
    [[ -d "$jcl_dir" && "$jcl_dir" != "$src" ]] && args+=(--jcl-source "$jcl_dir")

    if [[ -z "$cluster" ]]; then
        echo -e "${BLUE}🗺️  Estate graph (no model)${NC}"
        echo "=============================================="
        (cd "$REPO_ROOT" && "$DOTNET_CMD" run --project CobolToQuarkusMigration.csproj --no-build -- "${args[@]}") || return 1
        echo ""
        echo -e "  Slice of one cluster:  ${CYAN}./doctor.sh estate C01${NC}"
        echo -e "  Explore it in the portal:  ${CYAN}./doctor.sh portal${NC}  → Estate Mission Control"
        return 0
    fi

    local slice
    slice="$(cd "$REPO_ROOT" && "$DOTNET_CMD" run --project CobolToQuarkusMigration.csproj --no-build -- "${args[@]}" --slice "$cluster" 2>/dev/null)" || {
        echo -e "${RED}❌ No cluster '$cluster'. Run ./doctor.sh estate to list them.${NC}"
        return 1
    }
    echo "$slice"
    local selectors
    ensure_lma_cli || return 1
    selectors="$(printf '%s' "$slice" | lma_cli doctor-report slice-selectors)" || return 1
    echo ""
    echo -e "  Convert this slice:  ${CYAN}./doctor.sh convert-only --program ${selectors}${NC}"
}

# ── JCL ─────────────────────────────────────────────────────────────────────

# Where the JCL is: JCL_SOURCE_FOLDER when set, else the COBOL source folder, as the conversion reads it.
resolve_source_path() {
    local dir="$1"
    dir="${dir//\\//}"
    case "$dir" in
        [A-Za-z]:/*|//*)
            if command -v cygpath >/dev/null 2>&1; then
                dir="$(cygpath -u "$dir")" || return 1
            fi
            ;;
        /*) ;;
        *) dir="$REPO_ROOT/$dir" ;;
    esac
    printf '%s' "$dir"
}

conversion_source_dir() {
    resolve_source_path "${CONVERSION_SOURCE_OVERRIDE:-$(resolve_runtime_setting COBOL_SOURCE_FOLDER source)}"
}

jcl_source_dir() {
    resolve_source_path "$(resolve_runtime_setting JCL_SOURCE_FOLDER "$(conversion_source_dir)")"
}

current_run_output_dir() {
    local dir
    if [[ "$TARGET_LANGUAGE" == "Java" ]]; then dir="${JAVA_OUTPUT_FOLDER:-}"; else dir="${CSHARP_OUTPUT_FOLDER:-}"; fi
    [[ -z "$dir" ]] && return 0
    [[ "$dir" == /* ]] || dir="$REPO_ROOT/$dir"
    printf '%s' "$dir"
}

# The COBOL source of a program id, source-relative, or nothing when the estate does not have it.
program_source_for() {
    local root
    root="$(conversion_source_dir)" || return 1
    local found
    found=$(find -L "$root" \( -name .rekt-staging -o -name .preprocessed \) -prune -o \
        -type f \( -iname "$1.cbl" -o -iname "$1.cob" \) -print -quit 2>/dev/null)
    [[ -n "$found" ]] && printf '%s' "${found#"$root"/}"
}

# Turns --job into the programs those jobs run, read by the same parser that generates the jobs.
# A program with no source is reported rather than selected: selecting it would stop the run,
# and the job's step for it abends S806 until its source is added.
resolve_job_selection() {
    local jobs_arg errors listing
    jobs_arg="$(IFS=','; echo "${SELECTED_JOBS[*]}")"
    errors="$(mktemp)"
    # The CLI writes start-up lines to stdout; the result is the tab-separated lines.
    if ! listing=$(cd "$REPO_ROOT" && "$DOTNET_CMD" run --project CobolToQuarkusMigration.csproj -- \
            jcl-programs "$(jcl_source_dir)" --jobs "$jobs_arg" 2>"$errors"); then
        echo -e "${RED}❌ Could not resolve --job:${NC}"
        grep -v '^\s*$' "$errors" | tail -5 | sed 's/^/   /'
        echo -e "   Run ${GREEN}./doctor.sh jcl${NC} to list the jobs in the source."
        rm -f "$errors"
        return 1
    fi
    rm -f "$errors"

    local job file programs program rel missing=0 added=0 existing known
    echo -e "${CYAN}🧾 Jobs: ${#SELECTED_JOBS[@]} selected${NC}"
    while IFS=$'\t' read -r job file programs; do
        echo -e "  ${BOLD}$job${NC}  $file"
        if [[ -z "$programs" ]]; then
            echo -e "    no resolved estate programs; check procedure and utility diagnostics"
            continue
        fi
        IFS=',' read -ra _progs <<< "$programs"
        for program in "${_progs[@]}"; do
            rel="$(program_source_for "$program")"
            if [[ -z "$rel" ]]; then
                echo -e "    ${YELLOW}✗ $program${NC}  not in the source: its step abends S806 until it is added"
                missing=$((missing + 1))
                continue
            fi
            echo -e "    ${GREEN}✓ $program${NC}  $rel"
            known=false
            for existing in "${SELECTED_PROGRAMS[@]}"; do
                [[ "$existing" == "$rel" ]] && known=true && break
            done
            if [[ "$known" == "false" ]]; then
                SELECTED_PROGRAMS+=("$rel")
                added=$((added + 1))
            fi
        done
    done < <(printf '%s\n' "$listing" | grep $'\t')

    if [[ ${#SELECTED_PROGRAMS[@]} -eq 0 ]]; then
        echo -e "${RED}❌ None of the programs these jobs run is in the source, so there is nothing to convert.${NC}"
        echo -e "   Add their COBOL to source/, or generate the jobs alone with ${GREEN}./doctor.sh jcl${NC}."
        return 1
    fi
    [[ $missing -gt 0 ]] && echo -e "  ${YELLOW}$missing program(s) are not in the source and will not be converted.${NC}"
    return 0
}

# Per job, what it still needs before it runs end to end, read from the jobs-manifest.json in a
# run folder. Limited to --job when given.
print_jcl_job_summary() {
    local manifest="${1:-}/jobs-manifest.json"
    [[ -n "${1:-}" && -f "$manifest" ]] || return 0
    ensure_lma_cli || return 0
    lma_cli doctor-report jcl-jobs "$manifest" --jobs "$(IFS=','; echo "${SELECTED_JOBS[*]}")"
}

# Jobs from the JCL alone: parse, generate, and for C# build, without a model. The jobs run the
# converted programs, so this shows what a conversion would give the jobs and what they still lack.
run_jcl_jobs() {
    echo -e "${BLUE}🧾 JCL jobs (no model)${NC}"
    echo "=============================================="

    local jcl_dir
    jcl_dir="$(jcl_source_dir)"
    if [[ -z "$(find -L "$jcl_dir" -type f -iname '*.jcl' -print -quit 2>/dev/null)" ]]; then
        echo -e "${YELLOW}⚠️  No .jcl files under $jcl_dir.${NC}"
        echo -e "   Put the JCL, with its procedures and INCLUDE members, under source/ (or set JCL_SOURCE_FOLDER)."
        return 1
    fi

    if [[ -z "${TARGET_LANGUAGE:-}" ]]; then
        echo "🎯 Select Target Language"
        echo "  1) Java (Spring Batch)"
        echo "  2) C# (.NET)"
        read -p "Enter choice (1 or 2) [default: 1]: " lang_choice
        if [[ "$(echo "$lang_choice" | tr -d '[:space:]')" == "2" ]]; then
            export TARGET_LANGUAGE="CSharp"
        else
            export TARGET_LANGUAGE="Java"
        fi
    fi
    export_run_output_folder
    local run_dir
    run_dir="$(current_run_output_dir)"

    echo -e "${BLUE}Parsing JCL → output/rekt/${NC}"
    if ! (set -o pipefail; cd "$REPO_ROOT" && "$DOTNET_CMD" run --project CobolToQuarkusMigration.csproj -- \
            jcl-facts "$jcl_dir" --output-dir "$REPO_ROOT/output/rekt" 2>&1 | grep -E '^jcl-facts:|rror'); then
        echo -e "${RED}❌ jcl-facts failed.${NC}"
        return 1
    fi

    echo -e "${BLUE}Generating jobs → ${run_dir#"$REPO_ROOT"/}${NC}"
    if ! (set -o pipefail; cd "$REPO_ROOT" && "$DOTNET_CMD" run --project CobolToQuarkusMigration.csproj --no-build -- \
            jcl-jobs "$jcl_dir" --language "$TARGET_LANGUAGE" --output-dir "$run_dir" 2>&1 | grep -E '^jcl-jobs:|rror'); then
        echo -e "${RED}❌ jcl-jobs failed.${NC}"
        return 1
    fi

    if [[ "$TARGET_LANGUAGE" == "CSharp" ]]; then
        echo -e "${BLUE}Building the generated jobs${NC}"
        local build_log
        build_log="$(mktemp)"
        if (cd "$run_dir" && "$DOTNET_CMD" build -v q -nologo > "$build_log" 2>&1); then
            echo -e "  ${GREEN}✅ Compiles${NC}"
        else
            echo -e "  ${RED}❌ Does not compile:${NC}"
            grep -E ' error ' "$build_log" | head -10 | sed 's/^/   /'
            rm -f "$build_log"
            return 1
        fi
        rm -f "$build_log"
    elif command -v mvn >/dev/null 2>&1; then
        echo -e "${BLUE}Building the generated jobs (mvn compile)${NC}"
        local build_log
        build_log="$(mktemp)"
        if (cd "$run_dir" && mvn -q -B compile > "$build_log" 2>&1); then
            echo -e "  ${GREEN}✅ Compiles${NC}"
            echo -e "  Run a job: ${CYAN}(cd $run_dir && mvn spring-boot:run -Dspring-boot.run.arguments=--spring.batch.job.name=<JOB>)${NC}"
        else
            echo -e "  ${RED}❌ Does not compile:${NC}"
            grep -E 'ERROR' "$build_log" | head -10 | sed 's/^/   /'
            rm -f "$build_log"
            return 1
        fi
        rm -f "$build_log"
    else
        echo -e "  ${BLUE}Maven not found, so the jobs were not compiled. Build them with: (cd $run_dir && mvn compile)${NC}"
    fi

    print_jcl_job_summary "$run_dir"
    echo ""
    echo -e "${BOLD}Next:${NC} convert the programs the jobs run, so each step has its program and the converter"
    echo -e "is told the batch-program contract the job runner calls:"
    echo -e "  ${CYAN}./doctor.sh run --job <JOB> --language $TARGET_LANGUAGE${NC}   (or every job: ./doctor.sh run)"
}

# Validates REKT_PARSE_JOBS (set directly or by --parallel N) before a parse starts.
validate_rekt_parse_jobs() {
    local jobs="${REKT_PARSE_JOBS:-1}"
    if ! [[ "$jobs" =~ ^[0-9]+$ ]] || (( jobs < 1 || jobs > 16 )); then
        echo -e "${RED}❌ Parallel parse jobs must be a whole number from 1 to 16 (got '$jobs').${NC}"
        return 1
    fi
}

# Two runs writing to one output directory interleave their files, and the result
# looks like a single successful conversion. Each checkout (git worktree) has its own
# output folder, so only a run in this checkout is refused; runs elsewhere are left alone.
conversion_lock_file() {
    echo "$REPO_ROOT/output/.migration.lock"
}

# Prints the PID recorded in the lock when it is a live doctor.sh other than this one.
# A PID that has exited, or that now belongs to another program, is a stale lock.
conversion_lock_holder() {
    local lock="$1" pid command
    [[ -f "$lock" ]] || return 0
    pid="$(head -1 "$lock" 2>/dev/null | tr -cd '0-9')"
    [[ -n "$pid" && "$pid" != "$$" ]] || return 0
    kill -0 "$pid" 2>/dev/null || ps -p "$pid" >/dev/null 2>&1 || return 0
    # Git Bash's ps has no -o; an unreadable command line counts as a live holder.
    command="$(ps -o args= -p "$pid" 2>/dev/null)"
    [[ -z "$command" || "$command" == *doctor.sh* ]] || return 0
    echo "$pid"
}

release_conversion_lock() {
    local lock
    lock="$(conversion_lock_file)"
    if [[ "$(head -1 "$lock" 2>/dev/null)" == "$$" ]]; then
        rm -f "$lock"
    fi
}

# Prints the checkout a running conversion belongs to, or nothing when it cannot be
# told. doctor.sh and the portal both start the CLI in the checkout root, so the
# working directory decides; otherwise the checkout of the CobolToQuarkusMigration.dll
# on its command line (<checkout>/bin/<config>/<tfm>/).
conversion_process_checkout() {
    local pid="$1" dir="" args dll
    if [[ -e "/proc/$pid/cwd" ]]; then
        dir="$(cd "/proc/$pid/cwd" 2>/dev/null && pwd -P)"
    fi
    if [[ -z "$dir" ]] && command -v lsof >/dev/null 2>&1; then
        dir="$(lsof -a -p "$pid" -d cwd -Fn 2>/dev/null | sed -n 's/^n//p' | head -1)"
    fi
    if [[ -z "$dir" ]]; then
        args="$(ps -o args= -p "$pid" 2>/dev/null)"
        dll="${args%%CobolToQuarkusMigration.dll*}"
        if [[ "$dll" != "$args" && "$dll" == *" /"* ]]; then
            dll="/${dll#* /}"
            [[ "$dll" == */bin/* ]] && dir="${dll%/bin/*}"
        fi
    fi
    [[ -n "$dir" ]] || return 0
    (cd "$dir" 2>/dev/null && pwd -P) || echo "$dir"
}

# Refuses to start beside a conversion in this checkout, then takes the checkout's lock
# until doctor.sh exits. The lock covers doctor.sh runs from their first step (the build
# comes before the CLI starts); the process check covers runs started by the portal.
guard_concurrent_run() {
    local lock holder pid checkout blocking="" unknown=""
    lock="$(conversion_lock_file)"

    holder="$(conversion_lock_holder "$lock")"
    if [[ -n "$holder" ]]; then
        echo -e "${RED}❌ A migration is already running in this checkout (doctor.sh PID $holder).${NC}"
        echo -e "   Checkout: $REPO_ROOT (lock: $lock)"
        echo -e "   Two runs share one output folder and overwrite each other's files."
        echo -e "   Wait for it to finish, or stop it, then retry. Runs in other checkouts are not affected."
        return 1
    fi
    [[ -f "$lock" ]] && rm -f "$lock"

    # Matches a conversion, which always carries --source. The same assembly also runs
    # persistently as the MCP server and for short-lived subcommands; neither writes to
    # the output folder, and treating them as a run would block every conversion.
    for pid in $(pgrep -f "CobolToQuarkusMigration.dll .*--source" 2>/dev/null); do
        checkout="$(conversion_process_checkout "$pid")"
        if [[ -z "$checkout" ]]; then
            # A process that exited between pgrep and the lookup is not a running conversion.
            ps -p "$pid" >/dev/null 2>&1 || continue
            unknown="$unknown $pid"
        elif [[ "$checkout" == "$REPO_ROOT" ]]; then
            blocking="$blocking $pid"
        fi
    done
    if [[ -n "$blocking$unknown" ]]; then
        if [[ -n "$blocking" ]]; then
            echo -e "${RED}❌ A migration is already running in this checkout (PID${blocking}).${NC}"
            echo -e "   Checkout: $REPO_ROOT"
        else
            echo -e "${RED}❌ A migration is already running (PID${unknown}), and its checkout could not be read.${NC}"
            echo -e "   It may be writing to this checkout's output folder: $REPO_ROOT/output"
        fi
        echo -e "   Two runs share one output folder and overwrite each other's files."
        echo -e "   Wait for it to finish, or stop it, then retry. Runs in other checkouts are not affected."
        return 1
    fi

    mkdir -p "$(dirname "$lock")" 2>/dev/null
    if ! (set -o noclobber; printf '%s\n' "$$" >"$lock") 2>/dev/null; then
        holder="$(conversion_lock_holder "$lock")"
        if [[ -n "$holder" ]]; then
            echo -e "${RED}❌ A migration started in this checkout at the same moment (doctor.sh PID $holder).${NC}"
            echo -e "   Checkout: $REPO_ROOT (lock: $lock)"
            return 1
        fi
    fi
    trap release_conversion_lock EXIT
    return 0
}

# Lists what can be converted, so a selection is made from real names rather than guesses.
run_program_list() {
    require_portal_for_selection || return 1

    echo -e "${BOLD}Convertible programs${NC}"
    echo ""
    ensure_lma_cli || return 1
    curl -s --max-time 15 "$(portal_base)/api/modernization/programs" | lma_cli doctor-report program-list || {
        echo -e "${RED}❌ Could not read the program list from the portal.${NC}"
        return 1
    }
}

# Shows what a selection would convert, without calling a model.
show_dry_run() {
    echo ""
    echo -e "${BOLD}Dry run — nothing will be converted${NC}"
    echo ""
    echo -e "  Target language: ${GREEN}${TARGET_LANGUAGE:-Java}${NC}"
    echo -e "  Source folder: $(conversion_source_dir)"
    if [[ "${TARGET_LANGUAGE:-Java}" == "Java" ]]; then
        echo -e "  Java framework: ${GREEN}${JAVA_FRAMEWORK:-Quarkus}${NC}"
    fi
    if [[ ${#SELECTED_PROGRAMS[@]} -eq 0 ]]; then
        echo -e "  Programs: every program in the source folder (no --program or --job given)"
    else
        echo -e "  Programs (${#SELECTED_PROGRAMS[@]}):"
        printf '    %s\n' "${SELECTED_PROGRAMS[@]}"
    fi
    echo ""
    echo -e "  ${BLUE}All copybooks are included regardless of selection.${NC}"
    show_dry_run_plan
    echo -e "  Remove ${GREEN}--dry-run${NC} to convert."
    echo ""
}

# The assisted labels this run would give, from the parser evidence on disk, and which programs
# are unchanged since an earlier run of the same target. No model, no files written.
show_dry_run_plan() {
    local mode="${CONVERSION_DEPENDENCY_MODE:-$(resolve_runtime_setting CONVERSION_DEPENDENCY_MODE assisted)}"
    if [[ "$mode" != "assisted" ]]; then
        echo -e "  Dependency mode: ${GREEN}$mode${NC} (labels are shown for the default assisted mode only)"
        return 0
    fi
    local facts="$REPO_ROOT/output/rekt"
    if [[ ! -d "$facts" ]]; then
        echo -e "  ${YELLOW}No parser evidence yet: run ${GREEN}./doctor.sh rekt-parse${YELLOW} to see the labels.${NC}"
        return 0
    fi
    local lang_dir="java" target="Java/${JAVA_FRAMEWORK:-Quarkus}"
    if [[ "${TARGET_LANGUAGE:-Java}" == "CSharp" ]]; then lang_dir="csharp"; target="C#"; fi
    local args=(dependency-plan --source "$(conversion_source_dir)" --facts "$facts" --target "$target")
    [[ -d "$REPO_ROOT/output/$lang_dir" ]] && args+=(--record "$REPO_ROOT/output/$lang_dir")
    [[ -n "${PROGRAM_SELECTION:-}" ]] && args+=(--programs "$PROGRAM_SELECTION")
    [[ "${CONVERSION_RECONVERT_ALL:-}" == "true" ]] && args+=(--reconvert-all)
    echo ""
    echo -e "  ${BOLD}Assisted labels (from parser evidence):${NC}"
    local listing
    # The CLI logs start-up lines; the plan lines are the ones worth showing.
    if listing=$(cd "$REPO_ROOT" && "$DOTNET_CMD" run --project CobolToQuarkusMigration.csproj -- "${args[@]}" 2>&1); then
        printf '%s\n' "$listing" | grep -E '^(Assisted conversion|  [^ ]|Strict mode|No model)' | sed 's/^/  /'
    else
        echo -e "  ${YELLOW}Could not plan the labels:${NC}"
        printf '%s\n' "$listing" | grep -v '^\s*$' | tail -3 | sed 's/^/    /'
    fi
    echo ""
}

# Main command routing
main() {
    # Setup checks these itself so a missing tracked folder is reported, not silently recreated.
    [[ "${1:-doctor}" == "setup" ]] || mkdir -p "$REPO_ROOT/source" "$REPO_ROOT/output" "$REPO_ROOT/Logs"
    ensure_copilot_cli_for_build

    # Selector flags are pre-parsed so they may appear in any position. Repeating
    # --program selects more programs; the flags are removed before command routing.
    local positional=()
    local java_framework_selected=false
    local parallel_selected=false
    while [[ $# -gt 0 ]]; do
        case "$1" in
            --source)
                if [[ -z "${2:-}" ]]; then
                    echo "❌ --source requires a source directory" >&2; exit 1
                fi
                CONVERSION_SOURCE_OVERRIDE="$2"
                shift 2 ;;
            --program|--programs)
                if [[ -z "${2:-}" ]]; then
                    echo -e "${RED}❌ $1 requires a program name or path${NC}"; exit 1
                fi
                IFS=',' read -ra _names <<< "$2"
                local _n
                for _n in "${_names[@]}"; do
                    _n="${_n#"${_n%%[![:space:]]*}"}"
                    _n="${_n%"${_n##*[![:space:]]}"}"
                    [[ -n "$_n" ]] && SELECTED_PROGRAMS+=("$_n")
                done
                shift 2 ;;
            --job|--jobs)
                if [[ -z "${2:-}" ]]; then
                    echo -e "${RED}❌ $1 requires a JCL job or member name${NC}"; exit 1
                fi
                IFS=',' read -ra _names <<< "$2"
                local _j
                for _j in "${_names[@]}"; do
                    _j="$(echo "$_j" | xargs)"
                    [[ -n "$_j" ]] && SELECTED_JOBS+=("$_j")
                done
                shift 2 ;;
            --parallel)
                if [[ -z "${2:-}" ]]; then
                    echo -e "${RED}❌ --parallel requires a number of programs to parse at once${NC}"; exit 1
                fi
                export REKT_PARSE_JOBS="$2"
                parallel_selected=true
                shift 2 ;;
            --include-callees)
                INCLUDE_CALLEES=true; shift ;;
            --dry-run)
                DRY_RUN=true; shift ;;
            --reconvert-all)
                export CONVERSION_RECONVERT_ALL=true; shift ;;
            --clean-output)
                CLEAN_OUTPUT=true; shift ;;
            --language|--target-language)
                if [[ -z "${2:-}" ]]; then
                    echo -e "${RED}❌ $1 requires Java or CSharp${NC}"; exit 1
                fi
                case "$(echo "$2" | tr '[:upper:]' '[:lower:]')" in
                    java) export TARGET_LANGUAGE="Java" ;;
                    csharp|c#|cs) export TARGET_LANGUAGE="CSharp" ;;
                    *) echo -e "${RED}❌ Unknown language: $2 (use Java or CSharp)${NC}"; exit 1 ;;
                esac
                shift 2 ;;
            --java-framework)
                if [[ -z "${2:-}" ]]; then
                    echo "❌ --java-framework requires Spring or Quarkus" >&2; exit 1
                fi
                case "$(echo "$2" | tr '[:upper:]' '[:lower:]')" in
                    spring) export JAVA_FRAMEWORK="Spring" ;;
                    quarkus) export JAVA_FRAMEWORK="Quarkus" ;;
                    *) echo "❌ Unknown Java framework: $2 (use Spring or Quarkus)" >&2; exit 1 ;;
                esac
                export TARGET_LANGUAGE="${TARGET_LANGUAGE:-Java}"
                java_framework_selected=true
                shift 2 ;;
            *)
                positional+=("$1"); shift ;;
        esac
    done
    set -- "${positional[@]}"
    if [[ -n "$CONVERSION_SOURCE_OVERRIDE" ]]; then
        case "${1:-doctor}" in
            run|run-chunked|chunked|convert-only|conversion-only|convert|reverse-eng|reverse-engineer|reverse|resume) ;;
            *) echo "❌ --source is supported only for conversion and reverse-engineering commands" >&2; exit 1 ;;
        esac
    fi
    if [[ "$parallel_selected" == "true" ]]; then
        case "${1:-doctor}" in
            rekt|rekt-parse|rekt-full) ;;
            *) echo "❌ --parallel is supported only for rekt-parse and rekt-full" >&2; exit 1 ;;
        esac
    fi
    if [[ "$java_framework_selected" == "true" && "$TARGET_LANGUAGE" != "Java" ]]; then
        echo "❌ --java-framework cannot be combined with a non-Java target" >&2
        exit 1
    fi

    local job_callees=false
    if [[ ${#SELECTED_JOBS[@]} -gt 0 && "${1:-}" != "jcl" ]]; then
        resolve_job_selection || exit 1
        # A job runs end to end only if the programs its programs CALL are converted too, so
        # --job takes the call closure whenever the portal can supply it.
        if [[ "$INCLUDE_CALLEES" != "true" ]]; then
            if portal_is_up; then
                job_callees=true
            else
                echo -e "  ${YELLOW}⚠️  Programs these call are not added: the portal is not running.${NC}"
                echo -e "     Start it with ${GREEN}./doctor.sh portal${NC} to include them, or ignore this if they call nothing."
            fi
        fi
    fi

    if [[ ${#SELECTED_PROGRAMS[@]} -gt 0 ]]; then
        if [[ "$INCLUDE_CALLEES" == "true" ]]; then
            require_portal_for_selection || exit 1
            expand_callees
        elif [[ "$job_callees" == "true" ]]; then
            expand_callees
        fi
        validate_selection || exit 1
        export PROGRAM_SELECTION="$(IFS=','; echo "${SELECTED_PROGRAMS[*]}")"
        echo -e "${CYAN}🎯 Selection: ${#SELECTED_PROGRAMS[@]} program(s)${NC}"
    fi
    if [[ -n "${PROGRAM_SELECTION:-}" ]]; then
        PROGRAM_ARGS=(--programs "$PROGRAM_SELECTION")
    fi

    case "${1:-doctor}" in
        "setup")
            run_setup
            ;;
        "test")
            run_test
            ;;
        "run"|"run-chunked"|"chunked")
            # All run commands use the same function - chunking is auto-detected
            conversion_preflight
            run_migration
            ;;
        "convert-only"|"conversion-only"|"convert")
            conversion_preflight
            run_conversion_only
            ;;
        "jcl"|"jcl-jobs")
            run_jcl_jobs
            ;;
        "programs"|"list-programs")
            run_program_list
            ;;
        "estate"|"estate-graph")
            run_estate_graph "${2:-}"
            ;;
        "portal"|"web"|"ui")
            run_portal
            ;;
        "doctor"|"")
            run_doctor
            ;;
        "reverse-eng"|"reverse-engineer"|"reverse")
            run_reverse_engineering
            ;;
        "resume")
            guard_concurrent_run || exit 1
            run_resume
            ;;
        "monitor")
            run_monitor
            ;;
        "conversation")
            run_conversation
            ;;
        "chunking-health"|"chunk-health"|"chunks")
            check_chunking_health
            ;;
        "validate")
            run_validate
            ;;
        "rekt"|"rekt-parse")
            validate_rekt_parse_jobs || exit 1
            validate_parser_engine || exit 1
            run_rekt_parse || exit $?
            starforge_offer_teach rekt_parse
            ;;
        "rekt-ingest")
            run_rekt_ingest
            ;;
        "rekt-full")
            validate_rekt_parse_jobs || exit 1
            validate_parser_engine || exit 1
            run_rekt_full || exit $?
            ;;
        "rekt-status")
            run_rekt_status
            ;;
        "teach-parser")
            run_teach_parser "${@:2}"
            ;;
        "verify-ai-loop")
            run_verify_ai_loop "${@:2}"
            ;;
        "help"|"-h"|"--help")
            show_usage
            ;;
        *)
            echo -e "${RED}❌ Unknown command: $1${NC}"
            echo ""
            show_usage
            exit 1
            ;;
    esac
}

# Function to check chunking infrastructure health
check_chunking_health() {
    echo -e "${BLUE}🧩 Smart Chunking Health Check${NC}"
    echo "================================"
    echo ""
    
    local db_path
    db_path="$(get_migration_db_path)"
    
    # Check 1: Database existence
    echo -e "${CYAN}1. Database Status${NC}"
    if [[ -f "$db_path" ]]; then
        echo -e "   ${GREEN}✅ Database found:${NC} $db_path"
        local db_size=$(du -h "$db_path" 2>/dev/null | cut -f1)
        echo -e "   ${GREEN}✅ Size:${NC} $db_size"
    else
        echo -e "   ${YELLOW}⚠️  Database not found (will be created on first run)${NC}"
    fi
    echo ""
    
    # Check 2: Required process files
    echo -e "${CYAN}2. Smart Chunking Components${NC}"
    local components=(
        "Processes/SmartMigrationOrchestrator.cs:SmartMigrationOrchestrator (routes files by size)"
        "Processes/ChunkedMigrationProcess.cs:ChunkedMigrationProcess (conversion)"
        "Processes/ChunkedReverseEngineeringProcess.cs:ChunkedReverseEngineeringProcess (RE analysis)"
        "Chunking/ChunkingOrchestrator.cs:ChunkingOrchestrator (chunk coordination)"
    )
    for component in "${components[@]}"; do
        local file=$(echo "$component" | cut -d':' -f1)
        local desc=$(echo "$component" | cut -d':' -f2)
        if [[ -f "$REPO_ROOT/$file" ]]; then
            echo -e "   ${GREEN}✅ $desc${NC}"
        else
            echo -e "   ${RED}❌ $desc - MISSING${NC}"
        fi
    done
    echo ""
    
    # Check 2b: Required tables
    echo -e "${CYAN}3. Chunking Tables${NC}"
    if [[ -f "$db_path" ]]; then
        local tables=("chunk_metadata" "forward_references" "signatures" "type_mappings")
        for table in "${tables[@]}"; do
            resolve_sqlite3 2>/dev/null
            local exists=$($SQLITE3_CMD "$db_path" "SELECT name FROM sqlite_master WHERE type='table' AND name='$table';" 2>/dev/null)
            if [[ -n "$exists" ]]; then
                local count=$($SQLITE3_CMD "$db_path" "SELECT COUNT(*) FROM $table;" 2>/dev/null)
                echo -e "   ${GREEN}✅ $table${NC} ($count rows)"
            else
                echo -e "   ${YELLOW}⚠️  $table not found (created on first chunked run)${NC}"
            fi
        done
    else
        echo -e "   ${YELLOW}ℹ️  Tables will be created when database is initialized${NC}"
    fi
    echo ""
    
    # Check 4: Chunking configuration
    echo -e "${CYAN}4. Configuration (appsettings.json)${NC}"
    local config_file="$REPO_ROOT/Config/appsettings.json"
    if [[ -f "$config_file" ]] && command -v jq >/dev/null 2>&1; then
        local enabled=$(jq -r '.ChunkingSettings.EnableChunking // "auto"' "$config_file" 2>/dev/null)
        local max_lines=$(jq -r '.ChunkingSettings.MaxLinesPerChunk // 10000' "$config_file" 2>/dev/null)
        local max_tokens=$(jq -r '.ChunkingSettings.MaxTokensPerChunk // 28000' "$config_file" 2>/dev/null)
        local overlap=$(jq -r '.ChunkingSettings.OverlapLines // 500' "$config_file" 2>/dev/null)
        local parallel=$(jq -r '.ChunkingSettings.MaxParallelChunks // 3' "$config_file" 2>/dev/null)
        local resumable=$(jq -r '.ChunkingSettings.EnableResumability // true' "$config_file" 2>/dev/null)
        
        echo -e "   ${GREEN}✅ EnableChunking:${NC} $enabled (auto-detects large files)"
        echo -e "   ${GREEN}✅ MaxLinesPerChunk:${NC} $max_lines"
        echo -e "   ${GREEN}✅ MaxTokensPerChunk:${NC} $max_tokens"
        echo -e "   ${GREEN}✅ OverlapLines:${NC} $overlap"
        echo -e "   ${GREEN}✅ MaxParallelChunks:${NC} $parallel"
        echo -e "   ${GREEN}✅ EnableResumability:${NC} $resumable"
    else
        echo -e "   ${YELLOW}⚠️  Cannot parse config (jq not installed or config missing)${NC}"
        echo -e "   ${BLUE}ℹ️  Install jq: brew install jq${NC}"
    fi
    echo ""
    
    # Check 5: Recent chunk activity
    echo -e "${CYAN}5. Recent Chunk Activity${NC}"
    if [[ -f "$db_path" ]]; then
        resolve_sqlite3 2>/dev/null
        local recent=$($SQLITE3_CMD "$db_path" "
            SELECT run_id, source_file, 
                   COUNT(*) as chunks,
                   SUM(CASE WHEN status='Completed' THEN 1 ELSE 0 END) as completed,
                   SUM(CASE WHEN status='Failed' THEN 1 ELSE 0 END) as failed
            FROM chunk_metadata
            GROUP BY run_id, source_file
            ORDER BY run_id DESC
            LIMIT 5;
        " 2>/dev/null)
        
        if [[ -n "$recent" ]]; then
            echo -e "   Recent chunked files:"
            echo "$recent" | while IFS='|' read -r run_id file chunks completed failed; do
                local status_icon="✅"
                [[ "$failed" -gt 0 ]] && status_icon="⚠️"
                echo -e "   $status_icon Run $run_id: $file - $completed/$chunks chunks complete"
            done
        else
            echo -e "   ${BLUE}ℹ️  No chunked migrations yet${NC}"
        fi
    else
        echo -e "   ${BLUE}ℹ️  No migration history yet${NC}"
    fi
    echo ""
    
    # Check 6: Container Health
    echo -e "${CYAN}6. Container Health${NC}"
    
    # Check if container is running
    if command -v docker >/dev/null 2>&1; then
        if docker ps --format '{{.Names}}' | grep -qx "$PORTAL_CONTAINER"; then
            echo -e "   ${GREEN}✅ Container '$PORTAL_CONTAINER' is running${NC}"
        else
            echo -e "   ${YELLOW}⚠️  Container '$PORTAL_CONTAINER' is NOT running${NC}"
            echo -e "      (Run 'docker compose up -d' to start the containerized portal)"
        fi
    else
        echo -e "   ${YELLOW}⚠️  Docker not available - skipping container checks${NC}"
    fi
    echo ""
    
    # Check 7: Source file analysis
    echo -e "${CYAN}7. Source File Analysis${NC}"
    local cobol_files=$(find "$REPO_ROOT/source" -name "*.cbl" 2>/dev/null)
    if [[ -n "$cobol_files" ]]; then
        local large_file_count=0
        local total_lines=0
        
        while IFS= read -r file; do
            local lines=$(wc -l < "$file" 2>/dev/null | tr -d ' ')
            total_lines=$((total_lines + lines))
            if [[ "$lines" -gt 3000 ]]; then
                large_file_count=$((large_file_count + 1))
                echo -e "   ${YELLOW}📦 $(basename "$file")${NC} - $lines lines (will be chunked)"
            fi
        done <<< "$cobol_files"
        
        if [[ "$large_file_count" -eq 0 ]]; then
            echo -e "   ${GREEN}✅ No large files detected${NC} (all files < 3000 lines)"
        else
            echo -e "   ${YELLOW}📊 $large_file_count file(s) will use smart chunking${NC}"
        fi
        echo -e "   ${BLUE}ℹ️  Total lines across all files:${NC} $total_lines"
    else
        echo -e "   ${YELLOW}⚠️  No COBOL files found in source/${NC}"
    fi
    echo ""
    
    # Summary
    echo -e "${BLUE}═══════════════════════════════════════════════════════════════════════════${NC}"
    echo -e "${GREEN}💡 Smart Chunking Tips:${NC}"
    echo "   • Files >150K chars or >3000 lines auto-trigger chunking"
    echo "   • SmartMigrationOrchestrator routes files to appropriate process"
    echo "   • Full migration uses ChunkedMigrationProcess for conversion"
    echo "   • RE-only mode uses ChunkedReverseEngineeringProcess for analysis"
    echo "   • Monitor progress in portal: http://localhost:${DEFAULT_MCP_PORT}"
    echo "   • Adjust MaxLinesPerChunk in appsettings.json for tuning"
    echo ""
    echo -e "${GREEN}📊 Output Validation:${NC}"
    echo "   • Generated code is validated for completeness"
    echo "   • Large files are reassembled with proper ordering"
    echo "   • Cross-chunk references are resolved via SignatureRegistry"
    echo "   • Check output/<lang>/ folder for generated files"
    echo ""
}

# Run main function with all arguments
main "$@"
