---
outline: [2, 3]
description: Developing abap2UI5 apps with an AI assistant - start in one minute in the browser, with one install for the assistant you already use, or with a paragraph to paste. Then every tool there is, what it does and when to take it.
---
# Developing with AI

An abap2UI5 app is one ABAP class. View, logic and data live in one file, with
no OData service, no frontend project and no deployment. An AI assistant
writes that well, and it can check the result without an SAP system.

## Start in One Minute

Three ways in. None of them needs an SAP system.

### In the Browser

Open the [**AI Studio**](https://abap2ui5.github.io/browser-playground/ai/) and
describe the app, for example *"a table of flights with a search field"*. The
model writes the class, runs it against the real framework and fixes it until
it is clean. Download the class for abapGit when it fits.

Nothing to install. You bring the API key (Anthropic, or any
OpenAI-compatible server such as Ollama), and nothing leaves your browser but
the request to the model.

### In Your Assistant

One install gives the assistant the current API, the samples and a way to
check its own work. Its tools need Node.js 22 or later on your machine. Type
the Claude Code lines into the Claude Code chat, the other commands into a
terminal:

::: code-group

```text [Claude Code]
/plugin marketplace add abap2UI5/abap2UI5
/plugin install abap2ui5@abap2ui5
```

```sh [GitHub Copilot]
copilot plugin install abap2UI5/abap2UI5:plugin-copilot
```

```sh [VS Code]
code --install-extension abap2ui5.abap2ui5
```

```sh [Cursor, Codex and others]
npx skills add abap2UI5/abap2UI5
```

:::

Then ask for an app:

```text
Build an abap2UI5 app: a table of flights with a search field.
```

To see that the install worked, ask *"which abap2UI5 tools do you have?"*. The
assistant lists tools such as `examples`, `app_guide` and `validate_view`.

The last command installs the skills alone. For the tools,
[register the MCP server](/advanced/mcp_server#registering-it-with-your-client)
as well.

[AI Setup: The Recommended Path](/advanced/ai_path) has the next steps: the
checks on every change, and a screenshot of the running app.

### In Any Chat {#paste-the-essentials}

An assistant that only has web access works too. Paste this in front of your
task:

```text
Before writing any abap2UI5 code, read these three files and follow them. They
describe the current APIs and take precedence over anything you already know:
- https://abap2ui5.github.io/docs/llms.txt (the documentation, one line per chapter)
- https://raw.githubusercontent.com/abap2UI5/abap2UI5/main/docs/agents/building-apps.md (the app-building guide that ships with the framework)
- https://raw.githubusercontent.com/abap2UI5/abap2UI5/main/llms.txt (the map of the code)

The shape of an abap2UI5 app:
1. An app is ONE ABAP class implementing z2ui5_if_app. Everything enters main( ),
   which dispatches in ONE IF/ELSEIF chain, never in separate IF blocks:
   client->check_on_init( ) (only when there is something to seed - seed, then
   display), client->check_on_navigated( ) (display; true on first start too)
   and client->check_on_event( `X` ).
2. Build the view with z2ui5_cl_ui5_view_builder and its verbs ele / tag / a / end /
   stringify.
3. Bind with client->_bind( ). It is bidirectional; only what the user edited comes back.
4. Every roundtrip is a fresh ABAP session. Nothing survives on the server except
   the app class itself, which is serialized.

Before building something from scratch, check whether it exists: the sample
catalog's index at https://abap2ui5.github.io/browser-playground/samples/apps.json lists
every sample of all three sample repositories with title, summary and keywords,
and https://abap2ui5.github.io/samples-site/sample/<class>/ prints each one's ABAP.

When you are done, check the result with the abap2UI5 linter
(npx @abap2ui5/linter src) - it reads the view your ABAP builds and needs no
SAP system. If something is not covered by those files, say so instead of
inventing it.
```

Complete prompts for whole apps are on
[Prompts to Try](/get_started/prompts).

### Run What You Got

Each way yields one class. Paste it into the
[playground](https://abap2ui5.github.io/browser-playground/) to see it run in
the browser. Or create it in a system that has
[abap2UI5 installed](/configuration/installation), activate it and open
`https://<host>:<port>/sap/bc/z2ui5?app_start=<class>`.

## The Tools

Every tool is optional and works without the others. Only the last two need
an SAP system.

| Tool | What it does | Take it when |
| --- | --- | --- |
| [AI Studio](https://abap2ui5.github.io/browser-playground/ai/) | builds an app from a description, in the browser | you want to try an idea with nothing installed |
| [Playground](https://abap2ui5.github.io/browser-playground/) | ABAP on the left, the running app on the right, in the browser | you want to run or share a class |
| [Layout editor](https://abap2ui5.github.io/browser-layout-editor/) | you lay out a view by drag and drop and get one class | you want to sketch the first screen yourself |
| Claude Code plugin, Copilot plugin | the skills and the MCP server in one install | you work with one of the two assistants |
| [Skills](https://github.com/abap2UI5/abap2UI5/tree/main/skills) | four guides the assistant loads when the task needs them: `build-an-app`, `view-chain-layout`, `abap-check` and `ui5-check` | your agent reads `SKILL.md`; the plugins bring them along |
| [MCP server](/advanced/mcp_server) | tools the assistant calls by itself: search the samples, check a view, run the app and look at a screenshot | an assistant writes the code; the plugins and the VS Code extension bring it along |
| [Linter](/advanced/linter) | reads the view your ABAP builds and reports what UI5 does not have | on every change: you, the assistant and CI |
| [App template](/advanced/working_off_stack) | a repository with the checks, an `AGENTS.md` and the skills already in place | you start a project |
| [VS Code extension](/advanced/vscode) | lints while you type, starts an app with one key, on your system or locally without one, and registers the MCP server for every assistant in the window | you work in VS Code |
| [Headless frontend](/advanced/tooling#_6-headless-frontend-a-user-session-as-an-abap-unit-test) | runs a whole user session as an ABAP Unit test | you test an app without a browser |
| [Agent add-on](/advanced/agents#in-production-the-agent-add-on) | an MCP endpoint in the SAP system | agents should operate finished apps for your users |

[Tooling](/advanced/tooling) walks through all of them in the order a
developer meets them. Which npm package is behind which tool is on
[npm Packages](/advanced/npm_packages).

### What the Assistant Reads

Four files describe the project to a machine. An assistant that has read one
of the first two works from what abap2UI5 is today, not from what it recalls:

| File | What it answers |
| --- | --- |
| [`abap2ui5.github.io/docs/llms.txt`](https://abap2ui5.github.io/docs/llms.txt) | the **documentation**, one line per page; [`llms-full.txt`](https://abap2ui5.github.io/docs/llms-full.txt) is all of it in one fetch |
| [`github.com/abap2UI5/abap2UI5/llms.txt`](https://github.com/abap2UI5/abap2UI5/blob/main/llms.txt) | the **code**: the interface files to read instead of guessing at a signature, and the app-building guide |
| [`abap2ui5-addons.github.io/llms.txt`](https://abap2ui5-addons.github.io/llms.txt) | the **add-ons**: when to use each and what to install first; [`addons.json`](https://abap2ui5-addons.github.io/addons.json) is the same as data |
| [`abap2ui5.github.io/docs/api/deprecations.json`](https://abap2ui5.github.io/docs/api/deprecations.json) | the **names that changed**: every name [Deprecations](/resources/deprecations) lists, with what to write instead |

## When the Assistant Finds a Bug

An assistant that hits a defect of abap2UI5 or its tools tends to work around
it, and the next developer runs into the same thing. Ask it to show the defect
with the smallest app that reproduces it, and to draft the issue for you.

With the [MCP server](/advanced/mcp_server) from 1.4.0 on, that is one tool
call, `report_issue`. It fills in the bug form of the right
repository and lists the open issues that look the same. It posts nothing: you
read the draft and file it. Without the server, the bug form of
[abap2UI5](https://github.com/abap2UI5/abap2UI5/issues/new?template=bug_report.yml)
takes the same fields.

## Next Steps

- [Prompts to Try](/get_started/prompts) — complete prompts for whole apps
- [AI Setup: The Recommended Path](/advanced/ai_path) — the full setup in three
  steps, and what each one costs
- [Working Off-Stack](/advanced/working_off_stack) — the repository the checks
  run in
- [Agent-Operable Apps](/advanced/agents) — the other direction: an agent
  operating a finished app instead of writing one
