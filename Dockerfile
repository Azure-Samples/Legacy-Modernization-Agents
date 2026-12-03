# Project Starforge — Optional Containerized Portal & MCP Host
#
# What this image is for:
# - Runs the McpChatWeb portal (:5028) plus the published CobolToQuarkusMigration CLI
#   and embedded MCP server against bind-mounted host folders (Data/, Logs/, Config/,
#   source/, output/, Agents/Prompts/, contracts/) and the Neo4j graph container.
# - By default, ./doctor.sh portal runs McpChatWeb natively on the host; use this image
#   (via `docker compose up -d portal`) when you want a self-contained portal container
#   without installing the .NET 10 runtime on a shared VM or demo host.
# - Note: Starforge COBOL parsing (`./doctor.sh rekt-full`) and compile-gated conversions
#   (`dotnet build` / `mvn compile`) normally run on the host via `./doctor.sh`, because
#   this runtime image uses lightweight `aspnet:10.0` without .NET SDK or JDK/Maven.

# Build stage
FROM mcr.microsoft.com/dotnet/sdk:10.0 AS build
WORKDIR /src

# Copy solution and project files. NuGet.Config is optional (the [g] glob may match
# nothing): put one in the checkout root to restore from a private feed or proxy.
COPY Legacy-Modernization-Agents.sln NuGet.Confi[g] ./
COPY CobolToQuarkusMigration.csproj ./
COPY McpChatWeb/McpChatWeb.csproj McpChatWeb/
COPY CobolToQuarkusMigration.Tests/CobolToQuarkusMigration.Tests.csproj CobolToQuarkusMigration.Tests/
COPY McpChatWeb.Tests/McpChatWeb.Tests.csproj McpChatWeb.Tests/
COPY Parser/Starforge.Cobol/Starforge.Cobol.csproj Parser/Starforge.Cobol/
COPY Parser/Starforge.Cobol.Cli/Starforge.Cobol.Cli.csproj Parser/Starforge.Cobol.Cli/
COPY Parser/Starforge.Cobol.Tests/Starforge.Cobol.Tests.csproj Parser/Starforge.Cobol.Tests/
COPY Parser/Starforge.Cobol.ModelDiff/Starforge.Cobol.ModelDiff.csproj Parser/Starforge.Cobol.ModelDiff/
COPY Parser/Starforge.Cobol.Contract.Tests/Starforge.Cobol.Contract.Tests.csproj Parser/Starforge.Cobol.Contract.Tests/

# Restore dependencies; with a NuGet.Config only its feeds are used
RUN if [ -f NuGet.Config ]; then \
        dotnet restore Legacy-Modernization-Agents.sln --configfile NuGet.Config; \
    else \
        dotnet restore Legacy-Modernization-Agents.sln; \
    fi

# Copy all source code
COPY . .

# Publish CLI tool
RUN dotnet publish CobolToQuarkusMigration.csproj -c Release --no-restore -o /app/cli

# Publish Web Portal
RUN dotnet publish McpChatWeb/McpChatWeb.csproj -c Release --no-restore -o /app/web

# Runtime stage
FROM mcr.microsoft.com/dotnet/aspnet:10.0
LABEL org.opencontainers.image.title="Project Starforge Portal" \
      org.opencontainers.image.description="Optional containerized web portal (McpChatWeb), published CLI helpers, and MCP server for Project Starforge / Legacy Modernization Agents." \
      org.opencontainers.image.licenses="MIT"
WORKDIR /app

# Install sqlite3 (for SQLite inspection) and curl (for container healthchecks)
RUN apt-get update && apt-get install -y --no-install-recommends sqlite3 curl && rm -rf /var/lib/apt/lists/*

# Copy published web portal, CLI/MCP binaries, and built-in platform contracts/prompts/copybooks.
# Data/, Logs/, Config/, source/ and output/ are bind-mounted at runtime for persistence,
# and docker-compose.yml also bind-mounts Agents/Prompts/ and contracts/ so Prompt Studio
# edits and promoted dialect rules sync directly with the host checkout.
COPY --from=build /app/cli /app/cli
COPY --from=build /app/web /app/web
COPY --from=build /src/contracts /app/contracts
COPY --from=build /src/tools/system-copybooks /app/tools/system-copybooks
COPY --from=build /src/Agents/Prompts /app/Agents/Prompts

# Setup environment variables
# The aspnet base image sets ASPNETCORE_HTTP_PORTS=8080, and the portal listens on that
# variable when MCP_WEB_PORT is unset; compose publishes 5028.
ENV ASPNETCORE_HTTP_PORTS=5028
ENV Mcp__DotnetExecutable=dotnet
ENV Mcp__AssemblyPath=/app/cli/CobolToQuarkusMigration.dll
# The image has no doctor.sh to find the repository by: /app holds the mounted source/, output/,
# Data/, Logs/, Config/, Agents/Prompts/ and contracts/.
ENV REPO_ROOT=/app
ENV MIGRATION_CLI_ASSEMBLY=/app/cli/CobolToQuarkusMigration.dll

# Expose port
EXPOSE 5028

HEALTHCHECK --interval=15s --timeout=5s --start-period=20s --retries=3 \
    CMD curl -fsS http://127.0.0.1:5028/api/health/databases >/dev/null || exit 1

# Set entrypoint
WORKDIR /app/web
ENTRYPOINT ["dotnet", "McpChatWeb.dll"]
