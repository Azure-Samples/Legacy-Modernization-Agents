using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Doctor;

public sealed class DoctorPortalLaunchTests : IDisposable
{
    private readonly DoctorFixture _doctor = new();

    public DoctorPortalLaunchTests()
    {
        Directory.CreateDirectory(Path.Join(_doctor.Root, "Data"));
        Directory.CreateDirectory(Path.Join(_doctor.Root, "Logs"));
    }

    public void Dispose() => _doctor.Dispose();

    [Fact]
    public void LaunchPortalBackground_ReusesExistingPortalServingSameDatabaseWithoutKillingIt()
    {
        var dbPath = DoctorFixture.Posix(Path.Join(_doctor.Root, "Data", "migration.db"));
        var run = RunPortalScript($$$"""
            DEFAULT_MCP_PORT=58100
            _DOCTOR_INIT_PORT_CHECKED=1
            MCP_WEB_PORT_EXPLICIT=""
            port_listen_pids() { [[ "$1" == "58100" ]] && echo 4242 || true; }
            kill_port_listeners() { echo "KILLED:$1" >> "$REPO_ROOT/Logs/events.log"; return 0; }
            curl() { printf '{"sqlite":{"connected":true,"path":"%s"}}' "{{{dbPath}}}"; }
            DOTNET_CMD="fake_dotnet"
            fake_dotnet() { echo "LAUNCHED:$*" >> "$REPO_ROOT/Logs/events.log"; }
            launch_portal_background "{{{dbPath}}}"
            echo "REUSED=$PORTAL_REUSED PID=${PORTAL_PID:-none} URL=$PORTAL_URL"
            """);

        run.ShouldSucceed();
        run.StdOut.Should().Contain("Reusing existing portal at http://localhost:58100");
        run.StdOut.Should().Contain("REUSED=1 PID=none URL=http://localhost:58100");
        File.Exists(Path.Join(_doctor.Root, "Logs", "events.log")).Should().BeFalse();
    }

    [Fact]
    public void LaunchPortalBackground_SelectsNextFreePortWhenOccupiedByAnotherCheckoutAndPortNotForced()
    {
        var dbPath = DoctorFixture.Posix(Path.Join(_doctor.Root, "Data", "migration.db"));
        var otherDbPath = DoctorFixture.Posix(Path.Join(_doctor.Root, "other-checkout", "Data", "migration.db"));
        var run = RunPortalScript($$$"""
            DEFAULT_MCP_PORT=58100
            _DOCTOR_INIT_PORT_CHECKED=1
            MCP_WEB_PORT_EXPLICIT=""
            PORTAL_STARTUP_WAIT_SECONDS=1
            started_port=""
            port_listen_pids() {
                if [[ "$1" == "58100" || "$1" == "58101" ]]; then echo 4242;
                elif [[ -n "$started_port" && "$1" == "$started_port" ]]; then echo 5252;
                fi
            }
            kill_port_listeners() { echo "KILLED:$1" >> "$REPO_ROOT/Logs/events.log"; return 0; }
            curl() { printf '{"sqlite":{"connected":true,"path":"%s"}}' "{{{otherDbPath}}}"; }
            open_url_in_browser() { :; }
            DOTNET_CMD="fake_dotnet"
            fake_dotnet() {
                printf 'PORT=%s URLS=%s HTTP=%s\n' "$MCP_WEB_PORT" "$ASPNETCORE_URLS" "$ASPNETCORE_HTTP_PORTS" > "$REPO_ROOT/Logs/launched.env"
            }
            launch_portal_background "{{{dbPath}}}"
            wait "$PORTAL_PID" 2>/dev/null || true
            echo "REUSED=$PORTAL_REUSED URL=$PORTAL_URL"
            cat "$REPO_ROOT/Logs/launched.env"
            """);

        run.ShouldSucceed();
        run.StdOut.Should().Contain("using free port 58102 instead");
        run.StdOut.Should().Contain("REUSED=0 URL=http://localhost:58102");
        run.StdOut.Should().Contain("PORT=58102 URLS=http://localhost:58102 HTTP=58102");
        File.Exists(Path.Join(_doctor.Root, "Logs", "events.log")).Should().BeFalse();
    }

    [Fact]
    public void LaunchPortalBackground_ReplacesExistingListenerOnlyWhenPortExplicitlyForced()
    {
        var dbPath = DoctorFixture.Posix(Path.Join(_doctor.Root, "Data", "migration.db"));
        var otherDbPath = DoctorFixture.Posix(Path.Join(_doctor.Root, "other-checkout", "Data", "migration.db"));
        var run = RunPortalScript($$$"""
            MCP_WEB_PORT=58110
            MCP_WEB_PORT_EXPLICIT=1
            _DOCTOR_INIT_PORT_CHECKED=1
            PORTAL_STARTUP_WAIT_SECONDS=1
            killed=0
            port_listen_pids() {
                if [[ "$1" == "58110" && "$killed" == "0" ]]; then echo 4242; fi
            }
            kill_port_listeners() { killed=1; echo "KILLED:$1" > "$REPO_ROOT/Logs/events.log"; return 0; }
            curl() { printf '{"sqlite":{"connected":true,"path":"%s"}}' "{{{otherDbPath}}}"; }
            open_url_in_browser() { :; }
            DOTNET_CMD="fake_dotnet"
            fake_dotnet() {
                printf 'PORT=%s URLS=%s\n' "$MCP_WEB_PORT" "$ASPNETCORE_URLS" > "$REPO_ROOT/Logs/launched.env"
            }
            launch_portal_background "{{{dbPath}}}"
            wait "$PORTAL_PID" 2>/dev/null || true
            cat "$REPO_ROOT/Logs/events.log"
            cat "$REPO_ROOT/Logs/launched.env"
            """);

        run.ShouldSucceed();
        run.StdOut.Should().Contain("KILLED:58110");
        run.StdOut.Should().Contain("PORT=58110 URLS=http://localhost:58110");
    }

    private DoctorRun RunPortalScript(string body)
    {
        var functions = ExtractFunctions();
        var script = $$"""
            set -uo pipefail
            REPO_ROOT='{{DoctorFixture.Posix(_doctor.Root)}}'
            RED='' GREEN='' YELLOW='' BLUE='' CYAN='' BOLD='' NC=''
            DEFAULT_MCP_HOST='localhost'
            {{functions}}
            {{body}}
            """;
        return DoctorFixture.RunProcess(DoctorFixture.Bash, ["-c", script], _doctor.Root, _doctor.Env, TimeSpan.FromSeconds(30));
    }

    private static string ExtractFunctions()
    {
        var script = File.ReadAllText(Path.Join(DoctorFixture.RepoRoot, "doctor.sh"));
        const string start = "canonical_file_path() {";
        const string end = "# Function to stop background portal";
        var from = script.IndexOf(start, StringComparison.Ordinal);
        from.Should().BeGreaterThanOrEqualTo(0);
        var to = script.IndexOf(end, from, StringComparison.Ordinal);
        to.Should().BeGreaterThan(from);
        return script[from..to];
    }
}
