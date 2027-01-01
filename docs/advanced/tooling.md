---
outline: [2, 4]
description: The optional tooling around abap2UI5, in the order a developer meets it - playground, layout editor, Claude Code plugin and MCP server, VS Code extension, linter, headless frontend and agent add-on. Each with what it does, when to use it and how to start it.
---
# Tooling

Everything on this page is optional: an abap2UI5 app is one ABAP class and
needs no tools. The seven tools below add:

- trying an idea before a system is involved
- catching a broken view **before** it reaches a system
- seeing the app without leaving the editor
- testing it without a browser

They are listed in the order a developer meets them, from the first sketch to
the app in production. Each is independent of the rest, is a repository of its
own under [abap2UI5](https://github.com/abap2UI5) on GitHub and installs with
one command. A project that wants the checks from the first commit starts from
the [app-template](/advanced/working_off_stack); which npm package does what,
and which versions go together, is on [npm Packages](/advanced/npm_packages).

```
playground -> layout editor -> plugin + MCP server -> VS Code -> linter in CI -> headless frontend -> agent add-on 
(try it in    (sketch the      (an agent writes,      (write,     (every push,   (test a session   (agents use the
 the browser)  view, get a      checks and runs it,    lint, F9)   annotated)     in ABAP Unit)     app in the system)
               class)           no system)
```

## 1. Playground: ABAP in the browser

[**abap2ui5.github.io/browser-playground**](https://abap2ui5.github.io/browser-playground/)
— ABAP on the left, the running app on the right, all in the browser. The
framework is transpiled to JavaScript at build time; your class is compiled
when you press *Run*, in about 20 ms, and starts against an in-memory
database. No server, no SAP system, no account.

Two checkers read what you type. [abaplint](/technical/tools/abaplint) says
whether the ABAP compiles, against the real framework sources. The
[abap2UI5 linter](/advanced/linter) reconstructs the view your builder chain
produces and says whether it works on UI5 1.71: it finds, for example, a
control the release does not have or an icon that is in no icon font. Both
configurations are editable in a tab.

The playground also opens the samples. The
[sample catalog](https://abap2ui5.github.io/samples-site/) lists every sample of
all three sample repositories, searchable by what an app does, by the control
it builds and by the release your system runs. Each sample opens in the editor.
The three sources:
[**Learn**](https://abap2ui5.github.io/samples-site/#learn) for *“Where do I
start?”*, [**Controls**](https://abap2ui5.github.io/samples-site/) for *“Which
control does what?”* and [**Stack**](https://abap2ui5.github.io/samples-site/)
for *“Will my system run it?”*.

**Use it** to try a control, to reproduce a problem in a form somebody else
can open, and to read a sample next to its running app. **Share** puts every
open file into the URL fragment: a 2,500-character class becomes a link of
about 700 characters, and a fragment never leaves the browser. The same dialog
has *Download for abapGit*, a zip laid out as a repository, to bring the class
into a system.

Nothing to install: open the link. The source is
[abap2UI5/browser-playground](https://github.com/abap2UI5/browser-playground), and every
fenced example on this site with a **Run** button runs in it.

## 2. Layout editor: drag and drop, one class out

[**abap2ui5.github.io/browser-layout-editor**](https://abap2ui5.github.io/browser-layout-editor/)
— lay out a UI5 view by drag and drop, set its properties, bind its fields and
name its events. The result is **one ABAP class**: an abap2UI5 app with the
view, its data and its events, laid out like every sample. Controls and outline
are on the left, the canvas is in the middle, properties are on the right.
Canvas and code sit side by side: selecting a control marks the lines that
build it, and clicking a line selects the control.

The editor has no runtime and no metadata of its own. The class follows the
app template (`z2ui5_if_app`, `main( )` as the dispatcher, `view_display`,
`on_event`, `model_init`), so after the export it is ordinary code that does
not depend on the editor. Every control and property the palette offers exists
in UI5 1.71; a control inserted by its class name is whatever the canvas's UI5
says it is, and *Checks* says so.

**Use it** for the first version of a screen, such as a form, a table with a
search or a set of tabs. *Import XML* brings in an existing UI5 view, *Export*
downloads the class with its abapGit files, and *Copy share link* puts the
whole design in a URL.

```
Export → abapGit: New Offline → Import ZIP → pull → ?app_start=zcl_my_app
```

Nothing to install: open the link. The source is
[abap2UI5/browser-layout-editor](https://github.com/abap2UI5/browser-layout-editor).

## 3. Claude Code plugin and MCP server: the loop for an agent

[**abap2UI5/mcp-server**](https://github.com/abap2UI5/mcp-server) — gives an
AI coding agent the tools to find out whether the class it wrote **works**,
without an SAP system. The agent can check the view the ABAP builds and look at
a picture of it in seconds. It can deploy the class into a local sandbox,
transpile it to Node beside the framework, boot the app in a headless browser,
and read the errors and the screenshot, all on your machine. It works with any
MCP client: Claude Code, Cursor, VS Code in agent mode, Claude Desktop.

**Use it** whenever an assistant writes the code.
[AI Setup: The Recommended Path](/advanced/ai_path) puts it into three steps;
the step before any tool, a paragraph to paste, is on
[Developing with AI](/get_started/ai).

```sh
claude mcp add abap2ui5 -- npx --yes -p @abap2ui5/mcp-server abap2ui5-mcp
```

This gives the view checks; the screenshot, sandbox and run tools need more
setup, level by level, and `setup_status` tells the agent what else works on
this machine. For Claude Code the **plugin** bundles the server with the
framework's agent skills (building an app, the ABAP and UI5 pitfall catalogs,
the view-chain layout) in one install:

```text
/plugin marketplace add abap2UI5/abap2UI5
/plugin install abap2ui5@abap2ui5
```

For GitHub Copilot the same bundle is the Copilot plugin; the install command,
and the one for the skills alone, are on
[AI Setup: The Recommended Path](/advanced/ai_path#step-1-give-the-assistant-the-knowledge-and-the-tools).

[MCP Server](/advanced/mcp_server) has the details: what MCP means here, the
setup levels and every tool.

## 4. VS Code extension: lint while you type, F9 against a system

[**abap2UI5/vscode-extension**](https://github.com/abap2UI5/vscode-extension) —
puts editor, running app and activation into one window:

- **F9** on an app class starts it in a preview beside the source, against
  your real system
- **Ctrl+F3** activates the class and reloads the preview
- the linter runs while you type, so a broken view shows as an underlined line
  and not as a blank screen
- completion and hover for the UI5 API inside the builder chain
- an inspector: click a control, jump to the line that builds it
- a traffic log of every roundtrip
- a view preview that needs no system

**Use it** for the day-to-day loop against a system: the first tool on this
page that touches one.

```sh
code --install-extension abap2ui5.abap2ui5
```

It is on the VS Code Marketplace and on Open VSX, for VSCodium, Theia and SAP
Business Application Studio; every release also carries the `.vsix`. The
parts that talk to a system need the
[ABAP remote filesystem](https://marketplace.visualstudio.com/items?itemName=murbani.vscode-abap-remote-fs)
extension for the connection. [VS Code Extension](/advanced/vscode) has every
command and setting.

For an agent working in your editor, the extension registers the MCP server
above. It adds a second server of its own for your configured systems: the
agent can list the systems, search app classes and run a class on the real
system as a screenshot.

Since 0.31.0 the same system server carries the **app tools** (an agent
operating the app on your system through its JSON protocol, answering with
the agent snapshot) behind the setting `abap2ui5.agent.enableAppTools`.
[Agent-Operable Apps](/advanced/agents) describes them.

## 5. Linter in CI: every push, annotated

[**abap2UI5/linter**](https://github.com/abap2UI5/linter) — the view an app
builds exists only at runtime, so neither UI5 tooling nor the ABAP compiler
checks it. The linter reconstructs the view from the builder chain and judges
class and view together. It reports:

- controls, properties, aggregations and enum values that UI5 does not have, or
  does not have **yet** on the release you target
- bindings that point at nothing
- events nothing handles
- deprecated controls

With its render package installed it also loads every view in a headless
browser, which finds a view that fails to load at all.

The playground, the MCP server and the editor above run the same linter.
**Use it** in CI so that a project passes the same checks whether or not
somebody opens it in those tools. The GitHub Action:

```yaml
steps:
  - uses: actions/checkout@v4
  - uses: abap2UI5/linter@v0
    with:
      paths: src
      min-ui5: '1.71'
```

Findings are annotated onto the pull-request diff. The same run on your
machine, with no install:

```sh
npx @abap2ui5/linter src
```

The [linter page](/advanced/linter) has the rest: reading a finding, the two
checks, `--fix`, waiving a rule, and the baseline for switching it on over a
codebase that already exists.

## 6. Headless frontend: a user session as an ABAP Unit test

[**abap2UI5/headless-frontend**](https://github.com/abap2UI5/headless-frontend)
— `z2ui5_cl_frontend_sim` plays the browser's side of the roundtrip inside
ABAP. It builds the JSON request the UI5 frontend builds, hands it to the
framework and replays the response, in the same session and call stack, in a
plain ABAP Unit test.

```abap
DATA(sim) = z2ui5_cl_frontend_sim=>start( `Z2UI5_CL_FRONTEND_EXAMPLE` ).

sim->set_value( name = `MV_NAME` value = `World` ).
sim->click( `GREET` ).

cl_abap_unit_assert=>assert_equals( exp = `Hello World!`
                                    act = sim->get_message( ) ).
```

That is a full user session: type a name, press a button, read the result.

- It runs in milliseconds, with no browser, no driver and no network. When it
  fails, the ABAP stack trace points at your app.
- The app is addressed by the names its author wrote: `MV_NAME` is the bound
  attribute, `GREET` the event. A test does not break when a `VBox` becomes a
  `Grid`.
- The rendered XML is available through `get_view( )` for assertions.
- Popups, popovers, nested views, typed edits, table rows and a session
  resumed across requests are covered.
- An app instance the test prepared (a local test class, or an app given a
  constructor parameter) starts with `start_instance( NEW zcl_my_app( ) )`
  instead of a class name.
- The simulator needs abap2UI5 1.152.0 or later.

**Use it** for the tests between the unit test of a method and a browser driven
by Playwright: it covers the whole roundtrip without the browser. Install it
with abapGit next to the framework.

[Step 12](/tutorials/step-12#testing-the-roundtrip) of the walkthrough shows
such a test in a project. It is the test harness for abap2UI5 apps: the core's
own `z2ui5_cl_ui5_test` is deprecated in its favor
([Deprecations](/resources/deprecations#ui5-test)).

## 7. Agent add-on: apps operated by agents in the system

[**abap2UI5-addons/mcp-app-endpoint**](https://github.com/abap2UI5-addons/mcp-app-endpoint)
— an MCP endpoint inside the SAP system, written in ABAP. Any MCP client that
connects to a remote server over HTTP calls `/sap/bc/z2ui5_agent`, reads the
screen of an abap2UI5 app as structured data, fills its fields and fires its
events. It acts as the SAP user who logged on, through the app's own
`main( )`, with the app's own validation and `AUTHORITY-CHECK`s, and needs no
Node, no browser, no technical user and no second API next to the app. It
builds on the headless frontend above.

The add-on is not in a release yet; its status is on
[Agent-Operable Apps](/advanced/agents#in-production-the-agent-add-on).

**Use it** when the users of an app are AI agents (any MCP client) acting for
the people who log on. The endpoint is disabled after installation, only apps
that opt in are reachable, events that need a human are never fired by an
agent, and every call is audited.

Install with abapGit, in this order: the framework, the headless frontend,
then the add-on from the branch of your platform — `standard` for ABAP
Standard from 7.50, `cloud` for ABAP Cloud. Then connect a client:

```sh
claude mcp add --transport http abap2ui5-agent https://host:44300/sap/bc/z2ui5_agent \
  --header "Authorization: Basic $(printf '%s' 'USER:PASSWORD' | base64)"
```

[Agent-Operable Apps](/advanced/agents) has the snapshot an agent reads, the
four tools, the opt-in interface, the policies and the security model.

## Next Steps

- [Developing with AI](/get_started/ai) — the quick start for an assistant,
  and the same tools in one table
- [AI Setup: The Recommended Path](/advanced/ai_path) — three steps for an
  assistant that checks its own work
- [Working Off-Stack](/advanced/working_off_stack) — the app-template that has
  the linter and the agent setup wired in
- [Agent-Operable Apps](/advanced/agents) — the other direction: an agent
  operating a finished app instead of writing one
