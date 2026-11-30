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
WORKDIR /app

# Install sqlite3 for debugging/direct DB access if needed by the app
RUN apt-get update && apt-get install -y sqlite3 && rm -rf /var/lib/apt/lists/*

# Copy artifacts
COPY --from=build /app/cli /app/cli
COPY --from=build /app/web /app/web
# Note: We don't copy Config/Data/Logs/source/output here because we mount them for persistence & live updates

# Setup environment variables
# The aspnet base image sets ASPNETCORE_HTTP_PORTS=8080, and the portal listens on that
# variable when MCP_WEB_PORT is unset; compose publishes 5028.
ENV ASPNETCORE_HTTP_PORTS=5028
ENV Mcp__DotnetExecutable=dotnet
ENV Mcp__AssemblyPath=/app/cli/CobolToQuarkusMigration.dll
# The image has no doctor.sh to find the repository by: /app holds the mounted source/, output/,
# Data/, Logs/ and Config/. Portal-started runs use the published CLI (there is no SDK to build one).
ENV REPO_ROOT=/app
ENV MIGRATION_CLI_ASSEMBLY=/app/cli/CobolToQuarkusMigration.dll

# Expose port
EXPOSE 5028

# Set entrypoint
WORKDIR /app/web
ENTRYPOINT ["dotnet", "McpChatWeb.dll"]
