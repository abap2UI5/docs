---
outline: [2, 4]
description: The abap2UI5 VS Code extension - run the app from the editor on F9, check views while you type, write views with the linter's help, in VS Code and vscode.dev.
---
# VS Code Extension

The [**abap2UI5 extension for VS Code**](https://github.com/abap2UI5/vscode-extension)
runs your app next to its source, activates the class and checks the view with
the [linter](/advanced/linter) while you type. It works with any system running
abap2UI5, on-premise or cloud:

1. **Install** `abap2ui5.abap2ui5`, and `murbani.vscode-abap-remote-fs` to edit
   classes directly in the system ([Installing](#installing)).
2. **Connect**: run *ABAP FS: Connection Manager* to add your system, then
   *ABAP FS: Connect to an ABAP system*, and open your app class from the
   Explorer.
3. **Run**: press **F9** in the class, choose *Enter a launch URL…* the first
   time and log on with your SAP user. The app opens next to the source;
   **Ctrl+F3** (`Cmd+F3` on a Mac) activates the class and reloads it.

No system? Choose *Local (transpiled)* on the first F9 instead: the app then
[runs on your own machine](#running-the-app-locally), with a debugger and the
unit tests.

::: info Not in a release yet
These parts are on the extension's `main` branch and come with the release
after 0.33.0:

- [Debug App (No System)](#debugging-debug-app-no-system), *Try a Local
  Example*, *Live Preview (No System)* and *Explore UI5 Controls*
- the three agent tools of the
  [back channel](#the-back-channel-activation-push-unit-tests)
- the commands of
  [To the browser tools and back](#to-the-browser-tools-and-back)
- binding, *Add handler…* and *Add child* in *Control Properties*
- the `abap2UI5(unread)` markers, the abap2UI5 release read from the system, and
  the notice about a project linter of another release
- `.abap` files without another extension, and the views described under
  [The abap2UI5 activity bar](#the-abap2ui5-activity-bar)

In 0.33.0 itself the embedded preview stays blank; set `abap2ui5.openMode` to
`external` until the next release.
:::

## Installing

Install **abap2UI5** from the
[VS Code Marketplace](https://marketplace.visualstudio.com/items?itemName=abap2ui5.abap2ui5):
Extensions panel (`Ctrl/Cmd + Shift + X`) → *abap2UI5* → **Install**, or:

```sh
code --install-extension abap2ui5.abap2ui5
```

It needs VS Code 1.101 or later. It is also on
[Open VSX](https://open-vsx.org/extension/abap2ui5/abap2ui5), for VSCodium,
Eclipse Theia and SAP Business Application Studio. Without Marketplace access,
every [release](https://github.com/abap2UI5/vscode-extension/releases/latest)
carries the `.vsix` for *Install from VSIX…*.

A second extension depends on where your classes are:

- **In the system**: the
  [ABAP remote filesystem](https://marketplace.visualstudio.com/items?itemName=murbani.vscode-abap-remote-fs)
  opens and activates the objects. It needs the active ICF service
  `/sap/bc/adt` and, to save to a system older than about 7.51, its
  `abapfs_extensions` plugin installed there.
- **On disk only** (an abapGit checkout): an ABAP language extension such as
  `larshp.vscode-abap`, which the ABAP remote filesystem already brings along,
  for the syntax colors. Up to 0.33.0, F9, the checks and the snippets need it
  too; later the extension itself makes `.abap` files ABAP.

## The abap2UI5 activity bar

The **abap2UI5** icon in the activity bar is the place to start; everything in
it is in the Command Palette too:

| View | What it holds |
| --- | --- |
| **Development** | without a system: *Try a Local Example*, *Create New App*, *Connect SAP System*, *Check Connection*. With an app class in the editor: *Run App*, *Live Preview*, *Edit Preview Data* and the step that brings the change to the system. Below it favorites, recent apps, checks and tools |
| **Apps** | every app class of the workspace with run, preview and check on it |
| **Findings** | what the view check found in the repository, by rule, worst first |
| **Roundtrips** | the recent events of the running app; select one to see its request, its response and what changed in the model and the view |

## Running the app: F9

Put the cursor in a class implementing `z2ui5_if_app` and press **F9**. The app
opens in an embedded browser beside the source; the cursor stays where it was.
In any other class, F9 still toggles a breakpoint.

On the first F9 the extension asks where to run the app: on a system or
[locally](#running-the-app-locally). For a system it asks for the **launch
URL**, with `{class}` as the placeholder, and then for your user and password:

```
https://host:44300/sap/bc/z2ui5?app_start={class}&sap-client=100
```

For several systems, name them instead:

```jsonc [settings.json]
"abap2ui5.systems": [
  { "name": "DEV",     "url": "https://dev:44300/sap/bc/z2ui5?app_start={class}&sap-client=100" },
  { "name": "Sandbox", "url": "https://box:44300/sap/bc/z2ui5?app_start={class}" }
]
```

- *Select System* switches between them and can add one. The active system is
  remembered **per window**, credentials per host.
- *Set Launch URL* corrects a wrong URL.

`abap2ui5.openMode` sets **where the app opens**:

| `abap2ui5.openMode` | Where |
| --- | --- |
| `tab` (default) | an editor tab next to the code |
| `panel` | the bottom panel, with Terminal and Output |
| `external` | your normal browser, reusing your existing SAP session |

*Show the Preview in the Panel* and *Show the Preview in an Editor Tab* change
the setting and move a running app without restarting it.

### Why there is a local proxy

An embedded iframe has **no** SAP session, so a direct call would end in a
**401**. In `tab` and `panel` mode an auth proxy on `127.0.0.1` therefore logs
on for the preview. It also rewrites `Origin` and `Referer` for CSRF checks and
strips the headers that forbid embedding (`X-Frame-Options`, the
`frame-ancestors` CSP directive).

The `auth` field of the system's entry in `abap2ui5.systems` sets the logon:

| `auth` | How you log on | What is kept |
| --- | --- | --- |
| `basic` (default) | user and password, asked once per host — the ones you use in ADT | both in VS Code's SecretStorage |
| `certificate` | *Choose Client Certificate*: an X.509 certificate the system maps to your user, as a `.pfx`/`.p12` file or a PEM certificate and key | the file path, and the passphrase in the SecretStorage |
| `oauth` | *Load Service Key* once, with the key of an SAP BTP ABAP Environment instance; F9 then opens its logon in your default browser | the service key and the refresh token in the SecretStorage |
| `browser` | *Log On in Browser*: a browser window where you log on however the system asks — SAML 2.0 single sign-on, Kerberos, a certificate from the OS store, the logon form | nothing: the session cookies stay in memory for this window |

- **Expired logon** (`oauth`, `browser`): the preview offers **Log On Again**.
- **`oauth`** has not yet been verified against a real ABAP Environment.
- **`browser`** uses the Chromium that *Install Render Gate* downloads, or your
  own Chrome or Edge (`abap2ui5.logon.browserExecutable`), with a fresh profile
  that is deleted afterwards. It waits five minutes.
- **`certificate`** cannot use a certificate in the Windows certificate store
  or on a smart card with a non-exportable key.
- *Clear Stored SAP Credentials* forgets passwords, passphrases, certificate
  choices and service keys.
- Where none of this fits, use `external` mode.

A TLS certificate the proxy cannot verify, such as a self-signed one, is shown
with its fingerprint. *Trust This Certificate* accepts it for that system only;
*Forget Trusted Certificates* drops those answers again.

### When the preview stays white: the connection check

A wrong launch URL shows as a white preview without a message. *Check System
Connection* checks the URL's shape, the host, the logon, the ICF path and the
page itself, and names the fix for each failing step; the full report is in the
**abap2UI5** output channel. It is also the diagnosis step of the
[Quickstart](/get_started/quickstart#_3-first-launch).

### Reload on activation, not on save

Saving an ABAP class does not change what the server runs; only **activation**
does. So the preview reloads on activation:

| `abap2ui5.reloadOn` | Behavior |
| --- | --- |
| `activation` (default) | **Ctrl+F3** saves, activates through the ABAP remote filesystem and reloads. A plain save only marks the preview *not activated*; it then reloads as soon as the class is active, also when you activated it in Eclipse or with the ABAP remote filesystem's own button |
| `save` | Reload on every save — for setups where saving already publishes the change |
| `never` | Only F9, the reload button or the status bar |

### A class on disk: Push and Activate

In an app class that lives **on disk** (an abapGit checkout) Ctrl+F3 runs
**Push and Activate** instead: over ADT it writes the class and its local
includes (`.clas.locals_def.abap`, `.clas.locals_imp.abap`,
`.clas.testclasses.abap`) to the active system where they differ, activates them
and reloads the preview. The command *Push and Activate* does the same for any
class file. Activation errors land in the Problems panel, on their line.

- The class must already exist on the system; the push does not create it.
- You are asked before the first push of a class to a system, shown a diff when
  the server's version changed since your last push or F9, and asked for a
  transport request when the system wants one.
- Nothing is written while somebody else holds the lock.
- *Compare Class with Server* lists every part of the class before the push. A
  part only the server has is kept. A transfer that fails halfway names the
  parts that were written.
- A system with `"role": "production"` and Restricted Mode are refused.
- The push has not yet been tested against a real system.

### What the preview gives you beyond a browser tab

| In the preview | What it does |
| --- | --- |
| **Device widths, theme, language** | desktop, tablet (834px) and phone (414px), UI5 themes and logon languages |
| **Runtime errors** | go to the **abap2UI5** output channel, with file and line when the text names something in the class; a toolbar badge counts them |
| **Inspect (🎯)** | click a control to jump to the `ele( )` / `tag( )` call that wrote it; a row of a bound list leads to its template |
| **Model (`{ }`)** | the running app's JSON model as a document beside the code |
| **Traffic log** | every request of the proxy; a toolbar badge shows the duration of the last event |
| **Show Roundtrip** | the event and the model before and after one of the last 20 roundtrips, in the diff editor. Kept in memory only |
| **Replay Roundtrip** | sends a stored request once more and shows the new answer beside the recorded one |
| **Take App Screenshot (📷)** | the running app as a PNG, rendered headless through the same proxy |
| **Stateful reload (📌)** | with the pin on, the values of the class's own model paths survive a reload; without it, a reload is a fresh start |

::: warning A replay runs the event for real
Whatever its handler saves or posts happens a second time. *Replay Roundtrip*
asks every time and is not available in Restricted Mode.
:::

## Without a system: run, debug, test

All of this runs the repository's code on your machine, so it is desktop only
and refused in Restricted Mode.

### Running the app locally

Choose the built-in profile **Local (transpiled)** in *Select System*, or on F9
when no system is configured. F9 then transpiles the classes, interfaces, tables
and data elements of the project's folder (`.abapgit.xml`'s `STARTING_FOLDER`,
else `src/`), serves them on `127.0.0.1` and loads the app into the usual
preview. Events, the inspector, the live model and the traffic log work as
against a system.

There is no activation: a save in that folder and Ctrl+F3 rebuild and reload.
The build log is in the **abap2UI5 Local Backend** output. *Try a Local
Example*, in the **abap2UI5** activity bar, runs a bundled starter app this way.

- The first start installs the runtime (about 60 MB) and needs Node.js 22, npm,
  git and the network; it takes a minute, a rebuild takes seconds. UI5 itself
  comes from `sdk.openui5.org`.
- The server listens on loopback only and answers no request without a token
  that only the extension's proxy holds.
- A table the folder does not define or a class it does not contain fails at
  runtime. A `<class>.mock.json` is not applied yet.
- *Check System Connection*, *Run an App from the System* and the agent app
  tools do not work on this profile: there is no ADT behind it.

### Debugging: Debug App (No System)

*Debug App (No System)* — or F5 with the launch configuration of that name
(debugger type `abap2ui5-local`) — starts the app in the active editor on the
Local (transpiled) backend with the debugger of the
[browser playground](https://github.com/abap2UI5/browser-playground):

- breakpoints in the `.abap` files of the built folder, with an optional
  condition (`lv_x = 5`, `lv_x IS INITIAL`), and at `BREAK-POINT`
- a stop where your code raises an exception (the **RAISE EXCEPTION** filter)
- *Continue*, *Step Over*, *Step Into*, *Step Out*, *Pause* and the call stack
- locals, parameters, `me`'s attributes and the system fields, which you can
  open and change
- watches and hovers on a variable path (`ls_s-comp`, `lt_t[ 2 ]-field`,
  `zcl_x=>attr`), not on an expression

Limits:

- Only the workspace's own classes are stepped, not abap2UI5 or the standard
  library.
- It cannot attach, and it never reaches a real system.
- A stop longer than the frontend's request timeout (ten minutes in current
  abap2UI5 releases) ends the roundtrip with "No backend response".
- A runtime error raised by the runtime itself, such as a division by zero, is
  not stopped at; it ends the roundtrip with its dump.

### Unit tests: the Testing view

*Run Unit Tests (No System)* runs the ABAP Unit tests of one class or the whole
`src/` in the transpiled backend, in a terminal. VS Code's **Testing** view
lists the same tests by class and method, once you open it or a test include,
and the test include has run buttons in the gutter. A failure shows the
assertion's message with the expected and the actual value.

- The runner works per class and stops at the first failure. Running one
  method therefore runs its class, and a method that was never reached is shown
  as skipped, not as passed.
- It reports no source line, so a result sits on the method's declaration.

## Checking views while you type

The extension runs the [abap2UI5 linter](/advanced/linter) in the editor; the
findings are in the Problems panel before the app reaches a system:

| Check | When | What it reports |
| --- | --- | --- |
| **Property gate** (bundled) | while you type | a control or property that does not exist is an error; one newer than your floor (`abap2ui5.viewCheck.minUi5`, default 1.71) or deprecated is a warning |
| **abap2UI5 rules** (bundled) | while you type | defects that stay silent at runtime, such as a binding path the model does not have or an ABAP boolean written straight into the view |
| **Render gate** | on save and on demand | a view that fails to load in a headless Chromium |

The render gate is off until you run *Install Render Gate* once. That downloads
the checker and Chromium, needs no node or npm, and switches
`abap2ui5.viewCheck.render` on. It does not run in Restricted Mode.

**Quick fixes**, for findings with a mechanical correction:

| Action | Scope |
| --- | --- |
| lightbulb | one finding |
| *Fix All View Findings in This File*, also as a CodeLens above the class | the file |
| *Fix All View Findings in the Workspace* | every file, in one undo step |
| `source.fixAll.abap2ui5` in `editor.codeActionsOnSave` | the file, on save |

On any finding, the lightbulb also offers *suppress on this line*. It writes the
linter's own directive, so the line is waived in CI too.

**The repository config wins.** An `abap2ui5lint.jsonc` in the repo is what the
CLI and the Action check against, so it overrides the VS Code settings; they
fill in what it leaves out. The baseline is applied too: the file it names, or
`abap2ui5lint-baseline.json` beside it.

**The releases of the system.** After the first F9 the extension reads them and
shows them in the status bar:

- **UI5**: it offers, once per system, to align `viewCheck.minUi5` and
  `.distribution` with it.
- **abap2UI5**, read over ADT: the rules `abap2ui5-api-too-new` and
  `removed-api` are judged against it, unless the repository's
  `abap2ui5lint.jsonc` sets `abap2ui5`. With neither, `abap2ui5-api-too-new`
  stays silent and `removed-api` reports every removed name.

**What the checker could not read.** A value or call the linter cannot resolve
(a method result, a variable filled at runtime) is not judged. *Show
Reconstructed XML View* lists these at the end of the view. A later linter
release than the bundled one also marks each in the Problems panel, as the
Information entry `abap2UI5(unread)`.

**When the editor and CI may differ.** One notice per workspace says so when the
project's linter (`node_modules`, `package.json` or a workflow under
`.github/workflows/`) is another release than the bundled one. An open
`abaplint.jsonc` whose abap2UI5 pin is below the release the bundled linter
assumes gets a warning on its `branch` line.

## Writing the view

While you type:

| Help | What it offers |
| --- | --- |
| **Completion** | control names in `ele( )` / `tag( )`, their members in `a( )`, enum values, and every `z2ui5_if_client` method after `client->` |
| **Binding paths** | after `{`, the paths of the model derived from your class; inside an aggregation template the fields of the row come first |
| **Hover** | a member's type, `@since`, deprecation and API reference link; a client method's signature and documentation; what a binding path resolves to, or **missing** |
| **Inline annotations** | the finding, the UI5 `@since` and what a `PUBLIC` attribute costs per roundtrip, at the end of the line. Each can be switched off |
| **Snippets** | `z2ui5app`, `z2ui5main`, `z2ui5ele`, `z2ui5button`, `z2ui5table`, `z2ui5event`, `z2ui5popup`, `z2ui5navto` and more |

Commands that write or rewrite a chain:

| Command | What it does |
| --- | --- |
| **Format Document** | repairs the indentation of the builder calls in a chain, and touches nothing else |
| **Expand Abbreviation to a Chain** | Emmet for chains: turns `Page>content>Button*3` into the calls that build it, `#id`, `[attr=value]` and `{text}` included |
| **Extract to View Method** | moves the rest of the chain, from the `)->ele( )` under the cursor on, into a new helper method. It refuses what it cannot move safely |
| **Convert XML View to Builder Chain** | turns view XML, such as a UI5 demo kit sample, into the builder chain. What the builder cannot express becomes a `TODO` comment |

**Control Properties**, the view beside the preview, shows the control under the
cursor as a form; a change edits its `a( )` call. It also writes new code:

- **Bind** offers the public attributes whose type fits and writes
  `client->_bind( … )`. An attribute whose type cannot be resolved (a data
  element, `LIKE`) is listed but not offered.
- ***Add handler…*** writes `client->_event( … )` and the `WHEN` branch in the
  class's `CASE client->get_event( )`.
- ***Add child*** puts a control into one of the control's aggregations. It
  refuses a chain with comments in it.

Whatever is newer than your UI5 floor is grayed out with its `@since`.

### Seeing the view and the structure

| Feature | What it shows |
| --- | --- |
| **Show Reconstructed XML View** | the XML the builder calls produce, live beside the class, with the findings. **Go to Definition** on a line jumps to its builder call |
| **Preview View (No System)** | a **picture** of the view, without activation or launch URL. It uses the render gate |
| *Compare View Preview with HEAD* | the picture of the committed version beside the working tree |
| *Live Preview (No System)* | the view following your edits, also those in *Edit Preview Data* (the mock file) before you save, on one device or three side by side. A failed render keeps the last good picture, and a click on a control leads to its builder call. Event handlers run only with F9 |
| *Explore UI5 Controls* | the bundled UI5 API to search, with controls newer than your floor marked; inserts the builder call at the cursor |
| **Outline** | the `ele( )`/`tag( )` hierarchy as a tree |
| **Show App Navigation Map** | every app class in the workspace and each `nav_app_call( )` between them, as a clickable graph |
| **Show Examples for This Control** | uses of the control under the cursor in the [sample catalog](https://abap2ui5.github.io/samples-site/). It needs the sample checkouts under `abap2ui5.mcp.reposRoot` |

The picture of *Preview View* shows the data the class seeds literally; the
tables a `SELECT` would fill come from a `<class>.mock.json` next to the source.
*Generate Mock Data for This App* writes one. Several viewports in
`abap2ui5.viewPreview.viewport` render as a device matrix.

View and handler are connected by literals only. Inside a class these keys
follow them:

| Key | Works on |
| --- | --- |
| **Go to Definition** | `client->_event( 'GO' )` and the `WHEN 'GO'` that handles it, in both directions; a binding path, to the `TYPES` field that declares it |
| **F2** | renames an event, a control id or a bound attribute (`mv_title` and `{/MV_TITLE}` together) in all places at once |
| **Shift+F12** | lists the same places |

Everywhere else the ABAP extension's own references stay as they are.

### Starting from a template

- *New App from Template* offers a gallery: empty view, list, form, master &
  detail, popup.
- *New Project from Template* puts the same into an empty folder together with
  app-template's project files: `abaplint.jsonc`, `abap2ui5lint.jsonc`,
  `AGENTS.md`, the CI workflow running both checks and the abapGit files.
  [Working Off-Stack](/advanced/working_off_stack) describes that project.

### To the browser tools and back

On a `.clas.abap`, in the editor title's `…` menu and the editor's abap2UI5
context menu, on the desktop and on vscode.dev:

| Command | What it does |
| --- | --- |
| *Open in Browser Playground* | opens the class in the [playground](https://abap2ui5.github.io/browser-playground/){target="_self"}, with its `locals_def`, `locals_imp` and `testclasses` includes |
| *Open in Layout Editor* | opens the class in the [layout editor](https://abap2ui5.github.io/browser-layout-editor/){target="_self"} |
| *Copy Share Link* | puts the playground link in the clipboard |

In the other direction, `vscode://abap2ui5.abap2ui5/open?code=…` (or
`?src=<raw GitHub URL>`) opens a class unsaved, ready for F9; the browser
tools' *Open in… ▸ VS Code* writes that link.

- The source travels in the link. It is sent to no server, but lands in the
  browser's history, so the first open asks (`abap2ui5.browserTools.confirm`);
  *Copy Share Link* never asks.
- A link longer than 32,000 characters is never cut. The tool then fetches the
  class from GitHub, which works only when it is public there and identical to
  the editor; otherwise the command says why and stops.
- A class with a namespace (`/ns/cl_x`) opens in the layout editor only.
- On Windows a link over 2,000 characters is offered for the clipboard first.

### Migrating a classic report

*Migrate Classic Report to abap2UI5* (Command Palette, or the context menu of
a `*.prog.abap`) runs report2UI5, the converter described on
[Migrating Classic Reports](/advanced/report_migration). It writes the class,
opens it beside its migration report and puts every statement it refuses into
Problems.

- The first run offers *Install Report Converter*, which downloads the
  converter (about 2 MB) and verifies every file by checksum.
- A checkout of your own (`abap2ui5.report2cloud.path`, `ABAP_CLOUD_GUI_HOME`,
  or one under `abap2ui5.mcp.reposRoot`) wins over the download.
- Nothing is downloaded or run in Restricted Mode, and a class name with a
  namespace is not offered.

## For AI agents

The extension registers two MCP servers for every MCP client in the window, such
as Copilot agent mode or Claude Code:

- the [abap2UI5 MCP server](/advanced/mcp_server), which checks and runs an app
  **without** a system. That is step 1 of
  [AI Setup: The Recommended Path](/advanced/ai_path). Point
  `abap2ui5.mcp.reposRoot` at the folder holding the checkouts it uses.
- a server of its own for your configured **systems**:

| MCP tool | What the agent gets |
| --- | --- |
| `list_systems` | The configured launch systems and which one is active |
| `search_apps` | Class names on the system, via the ADT quick search |
| `run_app_on_system` | The app rendered **on the real system**, headless, as a screenshot. Refused on a system with `"role": "production"`. The `run_app` of the other server runs the transpiled sandbox |
| `get_traffic` | The proxy's recent requests with status and duration — to diagnose a blank `run_app_on_system` |
| `check_view_source` | The property gate over source the agent hands in, judged by the VS Code settings, not by a repository's `abap2ui5lint.jsonc` |
| `get_activation_result` | The last Push and Activate outcome per class in this window, yours or an agent's, with every activation message. Read-only |
| `push_and_activate` | Your Push and Activate, for class files on disk |
| `run_workspace_unit_tests` | The ABAP Unit results of one class or of `src/`, per method, run without a system |

The editor's own chat gets three read-only tools without an MCP client
(`abap2ui5.chatTools`): the findings of a document, the XML view reconstructed
from an app class, and the model of the running app.

System picks and credentials stay VS Code dialogs the agent never sees. The
tools never open a browser for a logon; they ask you to press F9 first.

### Operating an app on the system

The same server provides the four app tools of the
[MCP server](/advanced/mcp_server) — `app_list`, `app_start`, `app_describe` and
`app_act` — on your real system. [Agent-Operable Apps](/advanced/agents)
describes them and the snapshot of the screen they answer with.

The tools run on the active system **as you**, and an event may save, post or
delete data:

- They do nothing until you set `abap2ui5.agent.enableAppTools` in your
  **User** settings.
- The launch URL has to carry the class as a query parameter
  (`…?app_start={class}`).
- On a system whose profile says `"role": "production"`, `app_start` and
  `app_act` are refused.
- While `abap2ui5.agent.confirmActions` is on (the default), every event and
  the first `app_start` of a class open a dialog naming the system, the class,
  the event and the values sent: *Allow*, *Allow for This Session* or *Deny*.
  Deny, or no answer within two minutes, sends nothing.

### The back channel: activation, push, unit tests

- `push_and_activate` is off until you set `abap2ui5.agent.enablePush` in your
  **User** settings; allowing the app tools does not allow an agent to write
  code.
- Its questions go to **you** in a dialog, never to the agent: the first push of
  a class, every later one while `abap2ui5.agent.confirmActions` is on, a push
  over a change made on the server, and the transport request.
- It is refused, before anything is asked or sent, in Restricted Mode, on a
  production system, for a file outside the workspace and for a class with
  unsaved changes in the editor.
- `run_workspace_unit_tests` is refused in Restricted Mode. Like the Testing
  view it reports the methods after the first failure as skipped.

## In the browser

The extension also runs in [vscode.dev](https://vscode.dev), github.dev and
browser-based SAP Business Application Studio. What needs no process and no
socket works there:

- completion, hover, snippets, the outline and event navigation
- the property gate while typing and the workspace-wide check, with the
  repository's `abap2ui5lint.jsonc` as in CI
- the reconstructed XML view, *Convert XML View to Builder Chain* and the
  template gallery
- the Control Properties view, the navigation map and the findings view
- *Open in Browser Playground*, *Open in Layout Editor* and *Copy Share Link*

Desktop-only, and hidden from the palette on the web:

- F9 with the embedded preview and its tools
- Ctrl+F3, Push and Activate and everything else that uses ADT
- the Local (transpiled) profile, its debugger and the unit tests
- the render gate and the systemless view preview
- the fix-all commands, per file and for the workspace
- *Show Examples for This Control*, the report migration and the MCP servers

## The settings worth knowing

| Setting | Default | Meaning |
| --- | --- | --- |
| `abap2ui5.launchUrlTemplate` | – | Launch URL of a single system, `{class}` as the placeholder |
| `abap2ui5.systems` | `[]` | Several systems: `name`, `url` and optionally `auth`, `"role": "production"`, and the `minUi5` and `distribution` the view check uses while that system is active |
| `abap2ui5.openMode` | `tab` | `tab`, `panel` or `external` |
| `abap2ui5.reloadOn` | `activation` | When the preview reloads: `activation`, `save` or `never` |
| `abap2ui5.viewCheck.minUi5` | `1.71` | The UI5 version your system runs |
| `abap2ui5.viewCheck.distribution` | *(not decided)* | `sapui5` or `openui5`; undecided, a control from a SAPUI5-only library is a hint |
| `abap2ui5.viewCheck.live` | `true` | Run the property gate while typing |
| `abap2ui5.viewCheck.render` | `false` | Also run the headless render gate; *Install Render Gate* switches it on |
| `abap2ui5.viewCheck.showUnread` | `true` | Mark what the view checker could not read, as `abap2UI5(unread)` |
| `abap2ui5.viewPreview.theme` | `sap_horizon` | Theme the systemless preview renders in |
| `abap2ui5.viewPreview.viewport` | `1280x900` | Viewport(s); a comma-separated list is a device matrix |
| `abap2ui5.inlineFindings` | `problems` | The finding at the end of its line: `problems`, `all` or `off` |
| `abap2ui5.mcp.reposRoot` | – | Folder holding the `abap2UI5` / `samples-controls` / `linter` / `mcp-server` checkouts |
| `abap2ui5.agent.enableAppTools` | `false` | Allow agents to operate apps on the real system, as you |
| `abap2ui5.agent.confirmActions` | `true` | Ask before every acting step of an agent on the system |
| `abap2ui5.agent.enablePush` | `false` | Allow an agent's `push_and_activate` |
| `abap2ui5.browserTools.confirm` | `true` | Ask before a class's source goes into a browser tool's link |

The settings under `abap2ui5.agent.` and `abap2ui5.browserTools.`, and
`abap2ui5.mcp.reposRoot`, are read from your **User** settings only. In
Restricted Mode the same holds for `abap2ui5.systems`,
`abap2ui5.launchUrlTemplate` and `abap2ui5.viewCheck.render`.

Every command is in the Command Palette (`Ctrl/Cmd + Shift + P`) under
*abap2UI5*; the full
[command](https://github.com/abap2UI5/vscode-extension/blob/main/docs/commands.md)
and
[settings](https://github.com/abap2UI5/vscode-extension/blob/main/docs/settings.md)
tables are in the extension's repository, next to
[what has not been confirmed on a real system yet](https://github.com/abap2UI5/vscode-extension/blob/main/docs/verification.md).

## Next Steps

- [abap2UI5 linter](/advanced/linter) — the checks behind the diagnostics
- [MCP Server](/advanced/mcp_server) — building and running an app without a
  system
- [Agent-Operable Apps](/advanced/agents) — the app tools and the endpoint for
  production
- [Working Off-Stack](/advanced/working_off_stack) — the template project
