---
outline: [2, 4]
description: Setting up an AI agent for abap2UI5 development, step by step - the conventions file it reads, the checks it can run without a system, the MCP server that lets it build and look at an app, and the editor.
---
# Agent Setup

::: tip Start here
[AI Setup: The Recommended Path](/advanced/ai_path) has the steps and the
commands.
:::

What an AI assistant reads and can call in an abap2UI5 project, and what you
adapt for your own.

## Put the conventions in the repository

An agent reads `AGENTS.md` at the start of a session. Claude Code reads
`CLAUDE.md`, which in the template points to it. The
[app-template](/advanced/working_off_stack) ships an `AGENTS.md` with two
parts:

- **Your project:** the files, the commands, and the checks to run before every
  commit. Rewrite this part and add your own rules.
- **The essentials of building an app:** the class shape, the lifecycle, the
  view builder, binding and events. This part is generated; keep it.

The template also ships:

| | |
| --- | --- |
| `.claude/skills/` | four skills: a short `SKILL.md` each, with the long sections under `references/`, so an agent loads a section only when the task needs it |
| `.claude/skills/build-an-app/references/building-apps.md` | the full app-building guide |
| `.claude/settings.json` | an allowlist, so Claude Code runs `npm run check` and the other project scripts without asking |
| `.mcp.json` | the MCP server, registered for Claude Code |

To add these files to a project you already have, see
[step 2](/advanced/ai_path#step-2-let-it-check-its-own-work) of the recommended
path.

## Give it the checks {#give-it-the-gates}

`npm run check` runs abaplint and the [abap2UI5 linter](/advanced/linter)
without an SAP system, so an agent can check every class on its own.
[Step 2](/advanced/ai_path#step-2-let-it-check-its-own-work) installs both.

The linter reconstructs the view from the builder chain. It reports names UI5
does not have, properties that do not exist on the release you target, and
bindings that point at nothing.

## Give it the MCP server {#give-it-the-loop}

The [MCP server](/advanced/mcp_server) lets the agent search the samples, check
a view, and run and look at the app it wrote, also without a system. That page
has:

- [the registration](/advanced/mcp_server#registering-it-with-your-client) for
  each client
- [the setup levels](/advanced/mcp_server#setting-it-up): checking views needs
  the registration alone, running an app needs a browser and a first build
- [every tool](/advanced/mcp_server#the-tools), and
  [the order](/advanced/mcp_server#the-intended-loop) to use them in

## From the editor

The [VS Code extension](/advanced/vscode#for-ai-agents) registers the same MCP
server for every client in the window. It adds a second server for your
configured **systems**: an agent can search app classes, run an app on the real
system and get a screenshot. Once you allow it in your settings, the agent can
also operate an app there and, with the release after 0.33.0, push and activate
a class. Credential prompts stay VS Code dialogs that the agent never sees.

## Let it operate the app

An agent can also *operate* an app: read the screen as data, fill fields and
fire events, without a browser. It can do so in the local sandbox, on your
system from VS Code, and through an endpoint in the SAP system or in a CAP
server. [Agent-Operable Apps](/advanced/agents) covers all four.

## Next Steps

- [AI Setup: The Recommended Path](/advanced/ai_path) — the three steps and
  their commands
- [Working Off-Stack](/advanced/working_off_stack) — the template all of this
  assumes
- [Tooling](/advanced/tooling) — the same tools from the developer's side
