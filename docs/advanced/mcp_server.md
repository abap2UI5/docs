---
outline: [2, 4]
description: The abap2UI5 MCP server - the tools an AI coding agent gets to boot an app headless, read the errors and a screenshot, and search the samples; setup and the intended loop.
---
# MCP Server

An AI coding agent can write an abap2UI5 app, but without a system it cannot
find out whether the app **works**.
[**abap2UI5/mcp-server**](https://github.com/abap2UI5/mcp-server) gives it the
tools for that. It is an [MCP](https://modelcontextprotocol.io) server: a
program your AI client starts in the background, which gives the agent tools
it can call by itself. With them the agent can check a view and **look at a
picture of it**, deploy the class into a local sandbox, transpile it to Node
beside the framework, boot the app in a headless browser and read the errors.
All of that runs on your machine, with **no SAP system involved**.

It is published as `@abap2ui5/mcp-server` on npm and needs Node.js 22 or later.
In Claude Code, one command registers it
([other clients](#registering-it-with-your-client)):

```sh
claude mcp add abap2ui5 -- npx --yes -p @abap2ui5/mcp-server abap2ui5-mcp
```

The agent then works in this order:

1. `examples` - has somebody built it already?
2. `app_guide` - how an app is built.
3. `validate_view` and `screenshot_view` - is the view legal, and what does it
   look like? Takes seconds and needs no system.
4. `deploy_app` - takes the ABAP class and lints it.
5. `build_backend` - transpiles it to Node.
6. `run_app` - starts it headless: errors and a screenshot.
7. `pitfalls` - what a green run still does not prove.

## What "MCP" means here

MCP (Model Context Protocol) is a standard way for an AI client to talk to a
tool server. You register the server once with your client; from then on the
agent sees the tools with their descriptions and decides when to call one. You
do not call the tools yourself.

It works with any MCP client: Claude Code, Cursor, VS Code (Copilot agent
mode), Claude Desktop.

## Setting it up

For the usual case, follow
[AI Setup: The Recommended Path](/advanced/ai_path). This section is the
complete reference.

The setup has **levels**: stop at the level whose tools you want.

| Level | You install | Size, time | Tools you get |
|---|---|---|---|
| 0 | nothing but the server | about 47 MB, on the first start | the knowledge tools: guide, API reference, samples, docs search |
| 1 | the linter, which npm installs with the server; its render runtime and a browser for `screenshot_view` | nothing more; the render runtime 150 to 200 MB, a few minutes | `validate_view`, `fix_view`, `screenshot_view` |
| 2 | clones of the framework and the sample repositories | about 110 MB | the same tools offline, plus `scope_of` |
| 3 | a browser, and one build | a browser download; about a minute for the first build | `deploy_app`, `build_backend`, `run_app`, `interact_app`, `run_unit_tests`, `verify_app` and the `app_*` tools |

Level 3 does not need Level 2: without clones the server runs on the npm
package `@abap2ui5/node-runtime`. A tool whose prerequisites are missing
answers with a message that names what it needs; the server starts either way.
`setup_status` says what resolves, what is built and what is still missing.

### Level 0 — no checkout at all

The knowledge tools (`app_guide`, `api_reference`, `pitfalls`, `capabilities`,
`examples`, `read_example`, `docs_search`, `addons`, `scaffold_app`,
`add_agent_setup`, `generation_rules`) read files the repositories commit. With
no checkout there, they read the same files from GitHub, kept for a day in a
per-user cache. `A2UI5_MCP_REMOTE=0` or `A2UI5_MCP_OFFLINE=1` switches that off.
`docs_search` lists the pages through GitHub's API, which allows 60
unauthenticated requests an hour; a `GITHUB_TOKEN` in the environment raises
that. `playground_link`, `test_data` and `report_issue` need no setup either.

### Level 1 — check and see views

`validate_view` and `screenshot_view` reconstruct the view your ABAP builds,
check it against the UI5 API and photograph it: seconds per answer, no backend,
no transpile. Most work happens at this level.

`validate_view` and `fix_view` work as soon as the server is registered: the
linter is a peer dependency, so npm installs it along.

`screenshot_view` needs the linter's render runtime and a browser. With both,
`validate_view` also loads the view in that browser; without them it checks
controls and properties only, and says so. Register the server with the
runtime, then install the browser:

```sh
claude mcp add abap2ui5 -- npx --yes -p @abap2ui5/mcp-server -p @abap2ui5/linter-render abap2ui5-mcp
npx playwright install chromium
```

If the server is registered already, run `claude mcp remove abap2ui5` first.

Since 0.3.0 the server also finds a linter the project has installed;
app-template has `@abap2ui5/linter` as a development dependency. To run the
linter from a checkout instead:

```sh
git clone https://github.com/abap2UI5/linter        # AI_VIEW_CHECK_HOME
cd linter && npm ci
```

The server itself needs a checkout only for work *on* the server:

```sh
git clone https://github.com/abap2UI5/mcp-server && cd mcp-server && npm ci
```

### Level 2 — the sample catalogs and deploying (about 110 MB)

The Level 0 tools read local clones instead of the GitHub mirror: they work
offline and are as current as your last pull. A server started through `npx`
finds a clone only through the variable named beside it below, set in
[its registration](#registering-it-with-your-client). This level also adds
`scope_of`, which reads the OpenUI5 sources and needs an OpenUI5 checkout as
well: `OPENUI5_SRC`, else `../fork-openui5` beside the samples-controls clone.

```sh
git clone https://github.com/abap2UI5/abap2UI5          # A2UI5_HOME
git clone https://github.com/abap2UI5/samples-controls  # SAMPLES_CONTROLS_HOME
git clone https://github.com/abap2UI5/samples           # SAMPLES_HOME
git clone https://github.com/abap2UI5/samples-stack     # SAMPLES_STACK_HOME
cd abap2UI5 && npm ci && cd ../samples-controls && npm ci
```

`examples` needs only the clones, no install. It searches **every app the
three repositories hold** (several hundred) for a working use of a control or
pattern, such as a value help, a tree or navigation between two apps, and
answers with a whole class to read. One of the three clones is enough; a
missing clone is reported in the answer, not fatal. All three are sources of
the one [sample catalog](https://abap2ui5.github.io/samples-site/), which says
what each covers:
[Learn](https://abap2ui5.github.io/samples-site/#learn),
[Controls](https://abap2ui5.github.io/samples-site/),
[Stack](https://abap2ui5.github.io/samples-site/).

### Level 3 — see the running app (a browser, and a build)

Adds the run loop: `deploy_app`, `build_backend`, `run_app`, `interact_app`,
`run_unit_tests` and `verify_app`. The browser is for `run_app`,
`interact_app` and the boot stage of `verify_app`. `run_unit_tests` and the
four `app_*` tools need the build alone, `deploy_app` neither.

```sh
npx playwright install chromium
```

Where that download is blocked, `A2UI5_MCP_CHROMIUM` names a Chromium
executable you already have.

Then one `build_backend`. What it builds depends on what is there:

- **An abap2UI5 checkout:** it downloads the backend the framework's release
  workflow built for the checkout's version — about a minute — and afterwards
  transpiles only the deployed apps on top of it, a minute or two per build.
- **No abap2UI5 checkout** (since 0.3.0): it installs the npm
  package [`@abap2ui5/node-runtime`](/advanced/npm_packages) — the framework,
  already transpiled — once per release into `~/.abap2ui5-mcp`, and transpiles
  only the deployed apps against it. The first build takes up to a minute, every
  later one seconds.
- **`mode: "full"`** runs the corpus build: the framework and every port
  transpiled from source. **Budget tens of minutes** — it is for a checkout on
  an unreleased commit, not for an app of your own.

### Registering it with your client

**Claude Code:**

```sh
claude mcp add abap2ui5 -- npx --yes -p @abap2ui5/mcp-server abap2ui5-mcp
```

This registers it for the current project; `-s user` before `abap2ui5`
registers it for all of them. From a checkout instead:
`claude mcp add abap2ui5 -- node /path/to/mcp-server/server.mjs`.

**Cursor** (`.cursor/mcp.json`), **Claude Desktop**
(`claude_desktop_config.json`) and anything else reading the standard stdio
shape. **VS Code** (`.vscode/mcp.json`) wants the same object under a top-level
`"servers"` key instead of `"mcpServers"`:

```json
{
  "mcpServers": {
    "abap2ui5": {
      "command": "npx",
      "args": ["--yes", "-p", "@abap2ui5/mcp-server", "abap2ui5-mcp"]
    }
  }
}
```

To run a checkout instead, swap those two lines for `"command": "node"` and
`"args": ["/path/to/mcp-server/server.mjs"]`.

**With clones** of Level 1 or 2, add an `env` object beside `args`, with one
entry per clone. A server run through npx does not find them otherwise:

```json
"env": {
  "A2UI5_HOME": "/path/to/abap2UI5",
  "SAMPLES_CONTROLS_HOME": "/path/to/samples-controls"
}
```

In Claude Code, the same is `-e A2UI5_HOME=/path/to/abap2UI5` after the name
`abap2ui5` and before the `--`.

Set a variable only for a clone you have, and to its real path. Once it is set,
the server uses only that path: with a wrong one, the tools report the checkout
as missing and do not fall back to the linter npm installed, to the GitHub
mirror or, for `A2UI5_HOME`, to the `@abap2ui5/node-runtime` backend.

::: tip Using VS Code?
The [abap2UI5 extension](/advanced/vscode) registers this server for you,
without JSON, and adds a second one of its own for your real systems.
:::

## The tools

A tool or option newer than 1.0.0 names its release.

| Tool | What the agent gets |
| --- | --- |
| `setup_status` | What resolves, what is built, what is missing and how to fix it — in one read. The tool to call first, and whenever another one says something is missing |
| `capabilities` | Whether abap2UI5 can express a UI5 feature **at all**, from the verified capability map. Call it before writing ABAP |
| `app_guide` | **How to build an app**, live from the framework checkout: the app class template, lifecycle, the view-builder chain, binding, events, popups, navigation, portability |
| `scaffold_app` | The files a new project starts from, live from app-template — both lint configs, the CI workflow, the abapGit metadata, an `AGENTS.md`, the skills and a working app class. `{ class: "zcl_my_app" }` renames it throughout, including the sidecar's `CLSNAME`, which is what decides whether the object activates |
| `add_agent_setup` | Set up an **existing** project for AI work, from app-template: `AGENTS.md`, the skills, `.mcp.json`, both lint configs and the CI job, written into `project_dir`. Never overwrites a file; `package.json` and `.gitignore` only gain what is missing |
| `examples` | Search the three sample catalogs for a working use of a control or a pattern. Answers with a class to read, not a snippet |
| `read_example` | The source of a sample an `examples` hit named — the whole class, from the checkout or fetched from GitHub |
| `addons` | Whether an [add-on](/resources/addons) already does it, from the catalog of abap2UI5-addons: every add-on in groups, the ones matching a `query`, or one `repo` in full — the classes an app calls, a usage snippet and the abapGit repositories to install, in order. Since 1.3.0 |
| `api_reference` | The client API an app calls, `z2ui5_if_client`, parsed live **with its ABAP-Doc**: methods, parameters, defaults and the `cs_*` constants, looked up instead of guessed |
| `docs_search` | Full-text search over this documentation: page, heading, snippet and the published URL |
| `generation_rules` | The rulebook for porting a UI5 demo-kit sample into the samples-controls corpus — a different job from `app_guide` |
| `pitfalls` | The catalogs of defects **a green run does not catch**: `{ area: "abap" }` for abapGit import, activation, extended check, downport and runtime; `{ area: "view" }` for the oldest UI5 release. Every entry is a defect that actually shipped |
| `scope_of` | In/out-of-scope verdict for a UI5 control (since ≤ 1.71, not deprecated) |
| `validate_view` | **Seconds, not minutes**: the [linter](/advanced/linter)'s checks, from ABAP source or raw XML, judged by your project's own `abap2ui5lint.jsonc`. Findings come with severity, message, line and column, and what each rule that fired *means* |
| `fix_view` | The linter's **mechanical** fixes applied, and the corrected source handed back. Nothing is written, unless the call names a `file` and sets `write: true` |
| `screenshot_view` | **See the view in seconds**, with no build and no backend: reconstructed, rendered and returned as an image. Several viewports in one session, any theme, and preview data for the tables a `SELECT` would fill |
| `deploy_app` | Write the class, its abapGit metadata file (`.clas.xml`) and its test classes into a gitignored sandbox and abaplint it against the full framework context |
| `lint_abap` | The same abaplint run **without deploying**: the sandbox stays as it was, and a removed abap2UI5 API comes with its replacement. Since 1.4.0 |
| `deploy_folder` | Every ABAP object of a folder (classes with their includes, interfaces, tables, data elements) into the sandbox in one call, then abaplint — for an app of more than one class. All or nothing. Since 1.4.0 |
| `read_app` | A deployed app's source, read back as it sits in the sandbox, and whether the built backend already carries it |
| `build_backend` | Get the transpiled Node backend — the framework's released build, or its npm package, with only the deployed apps transpiled on top |
| `build_log` | The last build's full output, page by page — the error the result's short tail cut off |
| `run_app` | Boot any app class headless, return boot status, real page errors (benign UI5 noise filtered) and a full-page **screenshot as an image**. The *running* app, so it needs a `build_backend` first. Since 1.6.0, `ui5` boots it on another UI5 release (`"oldest"` is the newest 1.71 patch, `"newest"`, `"both"` for two pictures, or a release number) and `a11y: true` checks accessibility |
| `interact_app` | Boot the app, then click, fill, press and wait through a short script, and get the screenshot after it: the **event branch** of an app, without a system |
| `app_list` | The app classes the built backend can start — the deployed apps and the framework's own |
| `app_start` | Start an app and get its **agent snapshot**: fields with path, label, kind and value, actions with event and arguments, tables, messages — over the abap2UI5 JSON protocol, no browser |
| `app_describe` | The current snapshot of a session, from memory — no roundtrip |
| `app_act` | Fill fields and fire an event by name, validated against the snapshot and sent as the real model delta, and get the next snapshot |
| `call_handler` | One HTTP request to a deployed class implementing `if_http_extension` (a REST endpoint, a callback URL): status, content type and body. Served by the npm backend only. Since 1.4.0 |
| `run_unit_tests` | The test classes deployed with an app, run in the open-abap runtime: **assertions**, not pictures |
| `flow_record` | Keep a walk through an app as a test: the steps, as `app_act` takes them, are run three times and written to a `*.flow.json` with what each screen showed; what differs between the runs is left out. Since 1.6.0 |
| `flow_run` | Replay recorded flows: per step whether the screen still shows what was recorded, and the differences. Since 1.6.0 |
| `verify_app` | **The whole loop in one call** — validate, deploy, build, unit tests, recorded flows, boot — stopping at the first stage that fails and reporting every stage before it |
| `verify_project` | `verify_app` for a **folder**: `deploy_folder`, abaplint with the project's own `abaplint.jsonc`, build, every test class, the recorded flows, boot. Since 1.5.0 |
| `test_data` | Rows for the database tables of a project folder, from their `.tabl.xml`, written as `data/<table>.tabu.json` beside the folder. The local backend inserts them at boot, so an app that reads its own tables shows data. Since 1.6.0 |
| `playground_link` | A link that runs the class in the browser playground, with the source in the URL fragment: nothing is built or uploaded. Since 1.6.0 |
| `build_static` | A project folder as a **static site** that runs the app with no server: the backend is transpiled into the browser tab. `self_contained: true` ships UI5 inside the site. Since 1.5.0 |
| `migrate_report` | Convert a **classic ABAP report** into an app class of the abap-cloud-gui add-on, with its converter report2UI5, which converts the user interface and copies the logic as it is: the class files, the migration report (TODOs, what was not carried over) and the refusals with `file:row:col`. `deploy: true` also builds it here and answers the agent snapshot of its selection screen. Needs an abap-cloud-gui checkout of `main`: release 1.0.0 has an older converter |
| `backend` | `status` / `start` / `stop` / `restart` of the local express backend |
| `remove_app` | Delete a dev app from the sandbox, or list what is deployed |
| `report_issue` | A GitHub issue drafted for a defect in abap2UI5 or its tools, for **you** to file: a link with the text filled in, the markdown and open issues that look the same. Posts nothing. Since 1.4.0 |
| `tool_help` | The full description of one tool and of each of its arguments. The tool list an agent sees carries short texts only. Since 1.6.0 |

**`screenshot_view` or `run_app`.** `screenshot_view` photographs the **view**
(seconds, no backend, mock data), `run_app` photographs the **running app** (a
build, a real roundtrip, real behavior). Most iterations should end at the
first.

**`interact_app` or the `app_*` tools.** Both drive the running app.
`interact_app` clicks through a headless browser, by control id, CSS selector or
visible text, and hands back a picture. `app_start` and `app_act` speak the
protocol and hand back data: which fields the screen has and what is in them,
which events it offers, what the messages say. They refuse an act the screen
does not allow, and name what it does allow. Use the first for what only a
rendered page shows, the second for what an event *does*.
[Agent-Operable Apps](/advanced/agents) describes the
snapshot and the tools, which the VS Code extension, the agent add-on and
cap2UI5 implement as well.

**`migrate_report`** takes the source of an existing report, and its
`.prog.xml` for the real selection texts, and hands back a class that keeps the
report's structure.

- The converter is not part of the server and not on npm. It runs from a
  checkout of
  [abap-cloud-gui](https://github.com/abap2UI5-addons/abap-cloud-gui)
  (`ABAP_CLOUD_GUI_HOME`, else a sibling `../abap-cloud-gui`, with `npm ci`
  done). `setup_status` says when it is missing.
- With `deploy: true` the class goes into the sandbox together with the
  add-on's runtime and the popups it calls. The popups come from a checkout of
  their own, which `POPUPS_HOME` names. `app_act` with `CGUI_EXECUTE` then
  runs the report up to the first database table it reads, because the local
  backend does not have that table.
- [Migrating Classic Reports](/advanced/report_migration) has the details.

## System mode

With `A2UI5_MCP_SYSTEM_URL` set, the same server offers the app tools against a
**real SAP system**, logged on as the configured user: `system_status`,
`app_list`, `app_start`, `app_describe` and `app_act`. The sandbox tools are
not offered in this mode; register the server twice, once with and once without
the variable, to have both. An `app_act` there runs for real and may save, post
or delete data, so use a development system.

The logon is basic authentication only: `A2UI5_MCP_SYSTEM_USER` with
`A2UI5_MCP_SYSTEM_PASSWORD`, or `A2UI5_MCP_SYSTEM_PASSWORD_CMD`, a command that
prints the password. SSO and proxies are not supported. The
[README](https://github.com/abap2UI5/mcp-server#system-mode-operating-apps-on-a-real-sap-system)
of the server lists the variables and what to know before switching it on.

### Writing a class to the system

::: warning Experimental and opt-in
The three tools below are part of the server from 1.3.0 on. They have been
tested only against a simulated system in the server's own test suite,
**never against a real SAP system**. Expect differences on one,
use a development system, and read every answer.
:::

With `A2UI5_MCP_SYSTEM_WRITE=1` set **in addition to** `A2UI5_MCP_SYSTEM_URL`,
system mode lists three more tools that put a class on the system over the ADT
REST API. Without that variable they are not listed, and a call by name is
refused before anything is sent.

| Tool | What it does |
| --- | --- |
| `system_write_class` | Creates or updates a global class from its abapGit files — the source, optionally the test classes, and the description from the `.clas.xml`. Leaves the class inactive |
| `system_activate` | Activates the class and returns the activation messages, each with file, line and column |
| `system_unit_tests` | Runs the ABAP Unit tests of the class |

Restrictions:

- **Customer names only.** A class name has to start with `Z`, `Y` or a
  namespace; `A2UI5_MCP_SYSTEM_WRITE_ALLOW` narrows that to a pattern of your
  own. `Z2UI5_*` and SAP's own objects are always refused.
- **No transport request is chosen or created.** `package` is required, and
  every package but `$TMP` needs `transport`.
- **Nobody else's work is overwritten silently.** An existing class last
  changed by another user is refused unless the call says `overwrite: true`.
  One in another package than the one given is always refused.
- **No unprotected connection.** Over plain `http:` to another host, or with
  the certificate check switched off, the three tools refuse.
- **No lock is left behind.** Once the class is locked, the unlock is sent
  whatever happens.

Only the class is written, not its local class includes and no other object
type. Use abapGit to bring a whole repository onto a system.

## The intended loop

1. `capabilities` — check the feature is expressible, and how, before writing
   any ABAP.
2. `app_guide` — once per session, before writing any ABAP.
3. `scaffold_app` — when the user wants a project of their own rather than a
   class to paste into one that exists.
4. Write the class, then `validate_view` **and** `screenshot_view` — the
   findings and the picture, both in seconds. **Most iterations should end
   here.**
5. `deploy_app` — abaplint against the full framework context, with the
   app's test classes if it has any. `lint_abap` runs the same lint while
   writing, without a deploy.
6. `build_backend` — only the deployed apps are transpiled: seconds on the
   npm package, a minute or two in a checkout.
7. `run_app` — read the errors, look at the screenshot; `interact_app` to
   drive an event, `run_unit_tests` for the assertions. Then edit, validate,
   deploy, build, run again. `verify_app` does all of it in one call.
8. `pitfalls` before finishing — the defects no check here can see: what the
   class does on a *real* system, and what the view does on the *oldest* one.

## Good to know

- **The sandbox is gitignored.** Deployed apps land in the samples-controls
  checkout's `src/zz_dev/`, else the abap2UI5 checkout's `node/zz_dev/`, else
  `~/.abap2ui5-mcp/sandbox`, so nothing an agent deploys gets into a commit.
  To keep a finished app, move it into a real package.
- **The lint** of `deploy_app`, `lint_abap` and `deploy_folder` does not read
  your project's `abaplint.jsonc`; `verify_project` does.
- **Port:** the local backend listens on 3000 (`A2UI5_MCP_PORT` overrides).
- **Timeouts:** every spawned child is killed with its whole process tree when
  it exceeds its limit — lint and scope five minutes, unit tests ten, build
  thirty. `A2UI5_MCP_LINT_TIMEOUT_MS`, `A2UI5_MCP_SCOPE_TIMEOUT_MS`,
  `A2UI5_MCP_UNIT_TIMEOUT_MS` and `A2UI5_MCP_BUILD_TIMEOUT_MS` override them, in
  milliseconds.
- **Offline:** with the samples-controls checkout, UI5 modules are served
  from its local `@openui5` packages, so booting needs no network; without it
  they come from the CDN. Theme CSS is the exception: with network access it
  loads from the CDN and screenshots come out styled; without, apps render
  unstyled but structurally complete. `A2UI5_MCP_OFFLINE=1` forces the
  hermetic behavior.
- **Deployment to a real system** is done with abapGit. This server covers the
  local development loop; the one exception is the opt-in
  [`system_write_class`](#writing-a-class-to-the-system), for a single class.

## Next Steps

- [AI Setup: The Recommended Path](/advanced/ai_path) — the three steps this
  server is part of
- [abap2UI5 linter](/advanced/linter) — the checks behind `validate_view` and
  `screenshot_view`
- [VS Code Extension](/advanced/vscode) — registers this server for you, and
  adds the real-system tools
- [Agent-Operable Apps](/advanced/agents) — the `app_*` tools here, on a real
  system and as an endpoint in production
- [Migrating Classic Reports](/advanced/report_migration) — what
  `migrate_report` converts, refuses and leaves to you
