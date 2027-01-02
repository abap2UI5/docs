---
outline: [2, 4]
description: Setting up an AI agent for abap2UI5 development, step by step - the conventions file it reads, the checks it can run without a system, the MCP server that lets it build and look at an app, and the editor.
---
# Agent Setup

::: tip Start here
[AI Setup: The Recommended Path](/advanced/ai_path) is the short version: three
steps with the commands to run. This page explains what each step does.
:::

[Developing with AI](/get_started/ai) is the quick start and the list of
tools. This page covers what lets an assistant check its own work. The
sections follow the steps of the recommended path; each one is useful on its
own.

## Put the conventions in the repository

`AGENTS.md` tells an agent what *your project* is. Agents read it at the start
of a session; for Claude Code, which reads `CLAUDE.md`, the template has one
that points to it.

The [app-template](/advanced/working_off_stack) ships a short one written for
app-building:

- the project's own part: the files, the commands, and the checks to run
  before the work is done
- the essentials of the framework's app-building guide: the class shape, the
  lifecycle, the view builder, binding and events

The full guide is one file,
`.claude/skills/build-an-app/references/building-apps.md`. The four skills
under `.claude/skills/` are a short `SKILL.md` each, with the long sections
under `references/`, so an agent loads a section when the task needs it. The
template also ships a `.claude/settings.json` allowlist so an agent can run
`npm run check` without asking.

## Give it the checks {#give-it-the-gates}

The two checks of the template need no SAP system, so an agent can run them on
its own, once `npm ci` and `npx playwright install chromium` have installed
them:

```sh
npm run check
```

One of the two is the [abap2UI5 linter](/advanced/linter). It reconstructs the
view from the builder chain and reports the names UI5 does not have, the
properties that do not exist on the release you target, and the bindings that
point at nothing.

## Give it the MCP server {#give-it-the-loop}

The [**MCP server**](/advanced/mcp_server) lets the agent check, run and look
at the app it wrote, without a system. It works with any MCP client (Claude
Code, Cursor, VS Code); the command for Claude Code:

```sh
claude mcp add abap2ui5 -- npx --yes -p @abap2ui5/mcp-server abap2ui5-mcp
```

The tools an agent uses most:

| | |
| --- | --- |
| `examples` | search the three sample catalogs for a working use of a control or pattern (a value help, a tree, navigation between two apps). Answers with a class to read, not a snippet |
| `capabilities` | whether abap2UI5 can express a UI5 feature at all, from the verified capability map |
| `validate_view` | the linter's checks, in seconds, against your project's own config |
| `deploy_app` | write the class into a local sandbox and compile it |
| `build_backend` / `run_app` | get the framework already transpiled to Node, transpile the app on top, boot it headless, and hand back the errors **and a screenshot** |
| `pitfalls` | the defects a green run still does not catch — abapGit import, activation, the oldest UI5 release |

The command above is enough to check views. Screenshots of the running app
need a browser and a first build as well. The
[MCP Server page](/advanced/mcp_server) has these levels, every tool and the
order to use them in.

## From the editor

The [VS Code extension](/advanced/vscode) registers the same MCP server for
every client in the window: Copilot agent mode, Claude Code, anything else
speaking MCP. An agent in your editor has these tools without separate
configuration. Only when you keep checkouts of the abap2UI5 repositories,
point `abap2ui5.mcp.reposRoot` at the folder that holds them.

It adds a second server of its own for your configured **systems**. An agent
can list them, search app classes over ADT and get the app rendered on the real
system as a screenshot. With the release after 0.33.0, and once you allow it in
your settings, it can also push and activate a class. Every credential prompt
stays a VS Code dialog that the agent never sees.

## Let it operate the app

An agent can also *operate* the app it wrote. Four tools read the screen as
data, fill fields by model path and fire events by name, over the app's own
JSON protocol. They exist in four places:

- in the MCP server, against the local sandbox
- in the VS Code extension, against your system once you allow it
- as an MCP endpoint inside the SAP system, for agents working on behalf of
  users
- as an MCP endpoint inside a CAP server, for the apps of a CAP project

[Agent-Operable Apps](/advanced/agents) covers all four.

## Next Steps

- [AI Setup: The Recommended Path](/advanced/ai_path) — the three steps and
  their commands
- [Working Off-Stack](/advanced/working_off_stack) — the repository all of this
  assumes
- [MCP Server](/advanced/mcp_server) — the levels and every tool
- [Tooling](/advanced/tooling) — the human side of the same loop
- [Agent-Operable Apps](/advanced/agents) — agents filling fields and firing
  events, in the sandbox, on your system and in production
