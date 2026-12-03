# Third-Party Notices

This repository (`Legacy-Modernization-Agents`) is licensed under the [MIT License](LICENSE).
`Parser/Starforge.Cobol` and `samples/quickstart` are original works distributed under the repository's MIT License with zero external package dependencies.

This file summarizes third-party open-source components included in or referenced by this repository.

---

## 1. Vendored Frontend Libraries (`McpChatWeb/wwwroot/lib/cytoscape/`)

The Estate Mission Control graph view ships four client-side JavaScript files under `McpChatWeb/wwwroot/lib/cytoscape/` together with their full license texts:

- **Cytoscape.js** (`cytoscape.min.js`)
  - Copyright (c) 2016–2024, The Cytoscape Consortium
  - License: MIT — see `McpChatWeb/wwwroot/lib/cytoscape/LICENSE.cytoscape`
- **cytoscape-fcose** (`cytoscape-fcose.js`)
  - Copyright (c) i-Vis Research Group, Bilkent University
  - License: MIT — see `McpChatWeb/wwwroot/lib/cytoscape/LICENSE.cytoscape-fcose`
- **cose-base** (`cose-base.js`)
  - Copyright (c) 2019 iVis@Bilkent
  - License: MIT — see `McpChatWeb/wwwroot/lib/cytoscape/LICENSE.cose-base`
- **layout-base** (`layout-base.js`)
  - Copyright (c) 2019 iVis@Bilkent
  - License: MIT — see `McpChatWeb/wwwroot/lib/cytoscape/LICENSE.layout-base`
  - Includes an adapted singular-value-decomposition (`svd`) routine derived from **JamaJS** (`https://github.com/dragonfly-ai/JamaJS`) under the **Apache License, Version 2.0** (`http://www.apache.org/licenses/LICENSE-2.0`). The full Apache-2.0 license text is preserved inline in `McpChatWeb/wwwroot/lib/cytoscape/layout-base.js`.

---

## 2. Browser CDN Libraries (Not Redistributed in This Repository)

`McpChatWeb/wwwroot/index.html` loads the following browser libraries at runtime from public CDNs:

- **vis-network** (`9.1.2`) — Dual-licensed under Apache-2.0 OR MIT
- **Mermaid** (`10.x`) — MIT License

---

## 3. NuGet Package References (Restored at Build Time, Not Checked into Source)

### Application & Web Portal (`CobolToQuarkusMigration.csproj`, `McpChatWeb/McpChatWeb.csproj`)

| Package | License |
|---|---|
| `Azure.AI.OpenAI` | MIT |
| `Azure.Identity` | MIT |
| `Microsoft.AspNetCore.OpenApi` | MIT |
| `Microsoft.Copilot.SDK` | MIT |
| `Microsoft.Data.Sqlite` | MIT |
| `Microsoft.Extensions.AI` | MIT |
| `Microsoft.Extensions.AI.OpenAI` | MIT |
| `Microsoft.Extensions.Logging.Console` | MIT |
| `Neo4j.Driver` | Apache-2.0 |
| `System.CommandLine` | MIT |

### Test Projects Only (`*.Tests.csproj`)

| Package | License |
|---|---|
| `coverlet.collector` | MIT |
| `FluentAssertions` (`6.12.0` — pinned to Apache-2.0 release line) | Apache-2.0 |
| `Microsoft.AspNetCore.Mvc.Testing` | MIT |
| `Microsoft.NET.Test.Sdk` | MIT |
| `Moq` | BSD-3-Clause |
| `xunit` / `xunit.runner.visualstudio` | Apache-2.0 |

---

## 4. Optional External Runtime Services (`docker-compose.yml`)

- **Neo4j Community Edition container (`neo4j:5.15.0`)** — Pulled by Docker at runtime as an external database process and accessed over the Bolt network protocol via `Neo4j.Driver` (Apache-2.0). No Neo4j server code or GPL-licensed component is included in, modified by, or linked into this repository.
