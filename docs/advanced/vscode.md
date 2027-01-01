---
outline: [2, 4]
description: The abap2UI5 VS Code extension - run the app from the editor on F9, check views while you type, write views with the linter's help, in VS Code and vscode.dev.
---
# VS Code Extension

Developing an abap2UI5 app the plain way means three windows: the editor with
the class, a browser with the app, and the activation step between them. Change
a line, save, activate, switch to the browser, reload, look, switch back.

The [**abap2UI5 extension for VS Code**](https://github.com/abap2UI5/vscode-extension)
collapses that into one window. **F9** launches the app next to the source,
**Ctrl+F3** activates the class and reloads the preview, and the whole
[linter](/advanced/linter) runs in the editor while you type. It works with any
system running abap2UI5, on-premise or cloud — the only thing tying it to a
system is the launch URL you configure once. Without a system, F9 runs the app
transpiled on your own machine, with a debugger and the unit tests beside it.

## Installing

Install **abap2UI5** from the
[VS Code Marketplace](https://marketplace.visualstudio.com/items?itemName=abap2ui5.abap2ui5):
Extensions panel (`Ctrl/Cmd + Shift + X`) → search for *abap2UI5* → **Install**.
From the terminal:

```sh
code --install-extension abap2ui5.abap2ui5
```

It is on [Open VSX](https://open-vsx.org/extension/abap2ui5/abap2ui5) as well,
for VSCodium, Eclipse Theia and SAP Business Application Studio. Without
Marketplace access, every
[release](https://github.com/abap2UI5/vscode-extension/releases/latest) carries
the `.vsix` for *Install from VSIX…*.

Files ending in `.abap` are recognized as ABAP by the extension itself, so
F9, the checks and the snippets work on a fresh install. Syntax colors come
from an ABAP language extension such as
[ABAP](https://marketplace.visualstudio.com/items?itemName=larshp.vscode-abap);
install one beside it. Without one, the first ABAP file you open gets a
notice that offers it.

For the parts that talk to a system you also need an ABAP connection — the
[ABAP remote filesystem](https://marketplace.visualstudio.com/items?itemName=murbani.vscode-abap-remote-fs)
extension is what opens ABAP objects from the system and what the activation
step hands over to.

## The abap2UI5 activity bar

The extension adds an **abap2UI5** icon to the activity bar. Everything on
this page is also a command in the Command Palette; the activity bar is the
place to start when you do not know the command yet.

- **Development** is the entry view. Without a system it offers *Try a Local
  Example*, *Create New App*, *Connect SAP System* and *Check Connection*.
  With an app class in the editor it shows that app: *Run App* with the state
  of its last save or push, *Live Preview*, *Edit Preview Data*, and the step
  that brings your change to the system — *Push and Activate* and *Compare
  with Server* for a class on disk, *Activate* for one opened from the system,
  *Debug Locally* on the local backend. Below it: your favorites, the apps
  you ran recently, the checks and the tools.
- **Apps** lists every app class of the workspace with run, preview and check
  on it: the list that says which thirty apps a repository has.
- **Findings** groups what the view check found in the repository by rule.
- **Roundtrips** lists the recent events of the running app. Select one to
  see its request, its response, and what changed in the model and in the
  view since the response before it.

*Try a Local Example* is the shortest way in: it opens a starter app and runs
it on your own machine, without a system. The first run needs Node, npm, Git
and network access, and a trusted workspace.

## Running the app: F9

Put the cursor in a class implementing `z2ui5_if_app` and press **F9**. The app
opens in an embedded browser beside the source, and the cursor goes back to
where it was — even when the loading app tries to grab focus. In a class that
is *not* an abap2UI5 app, F9 keeps its usual meaning (toggle breakpoint), so
you do not lose the key.

On the first F9 the extension asks for the **launch URL**, with `{class}` as
the placeholder:

```
https://host:44300/sap/bc/z2ui5?app_start={class}&sap-client=100
```

Working against several systems is the normal case, so name them instead:

```jsonc [settings.json]
"abap2ui5.systems": [
  { "name": "DEV",     "url": "https://dev:44300/sap/bc/z2ui5?app_start={class}&sap-client=100" },
  { "name": "Sandbox", "url": "https://box:44300/sap/bc/z2ui5?app_start={class}" }
]
```

*"abap2UI5: Select System"* switches between them and can add one, so you never
have to find the JSON. The active system is remembered **per window** — two
windows can work against two systems at once — and credentials are stored per
host, so switching back and forth does not ask again.

**Where the app opens** is `abap2ui5.openMode`: `tab` (default, an editor tab
next to the code), `panel` (down with Terminal and Output) or `external` (your
normal browser, reusing your existing SAP session). Two commands move a running
app between tab and panel without restarting it.

### Why there is a local proxy

An embedded iframe has **no** SAP session, so a direct call would end in a
**401**. In `tab` and `panel` mode the extension therefore starts a small auth
proxy on `127.0.0.1` that logs on for the preview. It also rewrites `Origin` and
`Referer`, so that CSRF checks which validate the origin accept the app's POSTs.
To make embedding possible at all it strips `X-Frame-Options` and the
`frame-ancestors` CSP directive from the responses.

How the proxy logs on is the `auth` field of the system's entry in
`abap2ui5.systems`:

| `auth` | How you log on | What is kept |
| --- | --- | --- |
| `basic` (default) | user and password, asked once per host — the ones you use in ADT | both in VS Code's SecretStorage |
| `certificate` | an X.509 client certificate the system maps to your user, a `.pfx`/`.p12` file or a PEM certificate and key — *Choose Client Certificate* | the file path on this machine, the passphrase in the SecretStorage |
| `oauth` | OAuth 2.0 with the service key of an SAP BTP ABAP Environment instance — *Load Service Key* once, then F9 opens your default browser at the instance's logon | the service key and the refresh token in the SecretStorage, the access token in memory only |
| `browser` | a browser window the extension opens, where you log on however the system asks: SAML 2.0 single sign-on, Kerberos, a certificate from the OS store, the logon form — *Log On in Browser* | nothing: the session cookies stay in memory for this window |

An expired OAuth or browser logon is reported in the preview, which offers
**Log On Again**. The OAuth logon has not yet been verified against a real ABAP
Environment, among other things whether its UAA accepts the redirect to
`127.0.0.1` on a random port. The browser logon runs in the Chromium that
*Install Render Gate* downloads, or in your own Chrome or Edge
(`abap2ui5.logon.browserExecutable`), with a fresh profile that is deleted
afterwards; it is desktop only and waits five minutes. A certificate in the
Windows certificate store or on a smart card with a non-exportable key cannot
be used. The agent tools never open a browser: without a valid logon they ask
you to press F9 first. Where none of this fits, `external` mode opens the app in
your normal browser. *"abap2UI5: Clear Stored SAP Credentials"* forgets
passwords, passphrases, certificate choices and service keys alike.

The proxy verifies the system's TLS certificate. One it cannot verify — the
self-signed certificate of a typical development system — is shown with its
fingerprint, and *Trust This Certificate* accepts it for that system only;
*Forget Trusted Certificates* drops those answers again.

### When the preview stays white: the connection check

The most common first-run failure is a launch URL that is slightly wrong, and
its symptom in the preview is a white rectangle that says nothing. *"abap2UI5:
Check System Connection"* diagnoses it. The command walks the exact route F9
takes: the same URL expansion, the same stored credentials, the same proxy. It
reports step by step where a launch would end: the URL's shape, the host, the
logon, the ICF path, the page itself. Each failing step comes with its fix. The
full report lands in the **abap2UI5** output channel. This also works for a
system installed five minutes ago, which makes it the diagnosis step of the
[Quickstart](/get_started/quickstart#_3-first-launch).

### Reload on activation, not on save

Saving an ABAP class does not change what the server runs — only **activation**
does. So the preview reloads on activation:

| `abap2ui5.reloadOn` | Behavior |
| --- | --- |
| `activation` (default) | **Ctrl+F3** saves, activates through your ABAP tooling and reloads. Activations done any other way are noticed on the server and reload too. A plain save only marks the preview *not activated* |
| `save` | Reload on every save — for setups where saving already publishes the change |
| `never` | Only F9, the reload button or the status bar |

Activating from somewhere else works as well. While the preview shows the *not
activated* badge, the extension watches the class's ADT metadata on the server.
It reloads as soon as the class is active again, whether you used Ctrl+F3, the
ABAP remote filesystem's own button, or Eclipse.

### A class on disk: Push and Activate

In an app class that lives **on disk** — an abapGit checkout, the layout
app-template creates — Ctrl+F3 runs **Push and Activate** instead. The class and
its local includes (`.clas.locals_def.abap`, `.clas.locals_imp.abap`,
`.clas.testclasses.abap`) are written to the active system over ADT: locked,
written where they differ, unlocked, activated. Then the preview reloads. The
command *Push and Activate* does the same for any class file. Activation errors
land in the Problems panel on their line, in the file they belong to, and go
away with the next successful activation.

The class must already exist on the system; the push does not create it. You
are asked before the first push of a class to a system, shown a diff when the
server's version changed since your last push or F9, and asked for a transport
request when the system wants one. A lock held by somebody else is reported and
nothing is written. A system whose profile says `"role": "production"` and
Restricted Mode are refused. The push is tested against the ADT request and
response shapes of the open-source client `abap-adt-api`, not yet against a real
system.

**Compare Class with Server** answers the question before the push: it lists
every part of the class — the ones that differ, the ones that are equal, and
the ones only the server has, which a push keeps. Choose a row to open its
diff. The push itself is a separate step, and it checks the source once more
after it holds the lock, so an edit somebody made in between is caught. When
a transfer fails halfway, the message names the parts that were written.

### What the preview gives you beyond a browser tab

- **Device widths, theme and language** — desktop, tablet (834px) and phone
  (414px), UI5 themes and logon languages, to check a responsive app without
  leaving the editor.
- **Runtime errors land in the editor.** A thrown error, a failed assertion or
  a rejected promise inside an iframe is normally visible only in browser
  devtools — exactly the context switch the preview exists to avoid. They are
  forwarded to the **abap2UI5** output channel and counted in a toolbar badge.
  When the text names a binding path or identifier that appears in the class,
  the log adds the file and line under it.
- **Inspect (🎯)** — a one-shot element picker like the one in devtools: the
  hovered control is outlined, and a click jumps to the `ele( )` / `tag( )`
  call in the class that wrote it. A row inside a bound list lands on its
  template; an `id` written in the class settles the match outright.
- **Model (`{ }`)** — the running app's JSON model as a document beside the
  code: live values next to the statically known shape.
- **Traffic log with roundtrip timings** — the proxy sees every request, which
  makes it a free network tab. Every abap2UI5 event is one POST, and the
  toolbar shows the last one's duration as a badge. *"Is the backend slow or
  the UI?"* stops being a devtools trip.
- **Show Roundtrip and Replay Roundtrip** — *Show Roundtrip* picks one of the
  last 20 roundtrips and opens the model before and after it in the diff
  editor, naming the event and every model path the backend changed. *Replay
  Roundtrip* sends a stored request through the proxy once more and shows the
  new answer beside the recorded one. A replay runs the event for real —
  whatever its handler saves or posts happens a second time — so it asks every
  time, naming system, class and event, and is not available in Restricted
  Mode. The request and response bodies are kept in memory only.
- **Take App Screenshot (📷)** — the running app as a PNG for a bug report,
  rendered headless through the same proxy.
- **Stateful reload (📌)** — a reload is normally a fresh start, and the three
  clicks that reproduced the bug have to be clicked again on every activation.
  With the pin on, the model is captured before the reload and the class's own
  paths are restored into the fresh page.

## Without a system: run, debug, test

### Running the app locally

*Select System* offers a built-in profile, **Local (transpiled)**, next to the
configured systems, and F9 offers it when no system is configured at all. On it,
F9 collects the classes, interfaces, tables and data elements of the project's
folder (`.abapgit.xml`'s `STARTING_FOLDER`, else `src/`), transpiles them
against `@abap2ui5/node-runtime` with the [MCP server](/advanced/mcp_server)'s
backend, serves them on `127.0.0.1` and loads the app into the usual preview.
Events, the inspector, the live model and the traffic log work as against a
system. A save in that folder and Ctrl+F3 rebuild and reload: there is no
activation, the file on disk is the version. The build log is in the
**abap2UI5 Local Backend** output.

- The first start installs the runtime (about 60 MB) and needs Node.js 22, npm,
  git and the network; it takes a minute, a rebuild takes seconds. UI5 itself
  comes from `sdk.openui5.org`.
- It runs the repository's code on your machine, so it never starts in
  Restricted Mode. The server listens on loopback only and answers no request
  without a per-start token that only the proxy holds.
- Only what the folder holds exists: a table the folder does not define or a
  class it does not contain fails in the transpiled runtime. A
  `<class>.mock.json` is not applied yet.
- There is no ADT behind it: *Check System Connection*, *Run an App from the
  System* and the agent app tools do not work on this profile. Desktop only.

### Debugging: Debug App (No System)

*"abap2UI5: Debug App (No System)"* — or F5 with the launch configuration of
that name (debugger type `abap2ui5-local`) — starts the app in the active editor
on the Local (transpiled) backend with a debugger. It is the
[browser playground](https://github.com/abap2UI5/browser-playground)'s debugger,
run on your machine:

- breakpoints in the `.abap` files of the built folder, with a condition if
  wanted (`lv_x = 5`, `lv_x IS INITIAL`)
- *Continue*, *Step Over*, *Step Into*, *Step Out* and *Pause*, and the call
  stack
- per frame the locals and parameters, `me`'s attributes and the system fields;
  structures, tables and objects open in the Variables view, and a value can be
  changed there
- watches and hovers on a variable path (`ls_s-comp`, `lt_t[ 2 ]-field`,
  `zcl_x=>attr`), never an expression: nothing typed is run as code
- a stop where your code raises an exception (the **RAISE EXCEPTION** filter)
  and at `BREAK-POINT`

Only the workspace's own classes are stepped. abap2UI5 and the standard library
are not instrumented, so *Step Into* a framework call steps over it. There is no
attach and no configuration that names a system: the debugger never reaches a
real one. While it is stopped, the roundtrip stays open, and the app's frontend
gives up after its request timeout (ten minutes in current abap2UI5 releases)
with "No backend response". A runtime error raised by the runtime itself, such
as a division by zero, is not stopped at; it ends the roundtrip with its dump.
Desktop only, and not in Restricted Mode.

### Unit tests: the Testing view

*Run Unit Tests (No System)* runs the app's ABAP Unit tests in the transpiled
abap2UI5 backend through the MCP server's `abap2ui5-unit`, in a terminal, for
one class or the whole `src/`. The same tests are listed in VS Code's
**Testing** view: one entry per `*.clas.testclasses.abap`, with its test classes
and methods and the run buttons in the gutter of the test include. A failure
shows the assertion's message with the expected and the actual value.

The runner works per class and stops at the first failure. Running one method
therefore runs its class, and a method that was never reached is shown as
skipped, not as passed. It reports no source line, so a result sits on the
method's declaration. Nothing is searched or started until the Testing view is
opened or a test include is shown. Desktop only; Restricted Mode refuses a run.

## Checking views while you type

The extension runs the [abap2UI5 linter](/advanced/linter) in the editor, so
the findings land in the Problems panel before the app ever reaches a system:

- **The property gate** is bundled, needs no setup and runs **while you type**,
  shortly after each pause. It resolves every control and property against the
  UI5 metadata snapshot: a control that does not exist is an error, anything
  newer than your floor (`abap2ui5.viewCheck.minUi5`, default 1.71) or
  deprecated is a warning.
- **The abap2UI5 rules** come with it — the defects that stay silent at
  runtime, from a hand-written binding path the model does not have to an
  ABAP boolean written straight into the view.
- **The render gate** is the expensive one and stays on save and on demand.
  Install it once with *"abap2UI5: Install Render Gate"*. The command downloads
  a self-contained checker bundle and Chromium into the extension's storage. It
  runs everything with VS Code's own runtime, so the machine needs no node, npm
  or PATH setup.
- **The system can answer the settings.** After the first F9 the extension
  reads the system's `sap-ui-version.json` and offers, once per system, to
  align `viewCheck.minUi5` and `.distribution` with what the system actually
  runs. The detected version stays visible in the status bar. It also reads
  which abap2UI5 release the system runs (the `version` constant of
  `z2ui5_if_app`, over ADT), shows it beside the UI5 version and judges the
  release-gated rules `abap2ui5-api-too-new` and `removed-api` against it -
  unless the repository's `abap2ui5lint.jsonc` sets `abap2ui5`, which wins as
  in CI. Without ADT authorization those rules simply stay silent.
- **What the checker could not read is marked.** A value or call the linter
  cannot resolve — a method result, a variable filled at runtime — is dropped
  from the view the rules judge, so a clean file is clean only as far as it was
  read. With a linter release that places these, each one is an Information
  entry `abap2UI5(unread)` in the Problems panel, counted apart in the status
  bar; there is nothing to fix or waive about it, and
  `abap2ui5.viewCheck.showUnread` switches the markers off. The bundled linter
  does not place them yet, but *Show Reconstructed XML View* already lists what
  was dropped at the end of the view.

**Quick fixes.** Every finding whose correction is mechanical carries that
correction, and the lightbulb offers it. *Fix all in this file* is available as
a command and as a CodeLens above the class. *Fix All View Findings in the
Workspace* does the same for every file in one undo step, and
`source.fixAll.abap2ui5` does it for `editor.codeActionsOnSave`. The other quick
fix on any finding is **suppress on this line**, which writes the linter's own
directive. So a finding you waive here is waived in CI too, and a line waived in
CI is no longer underlined here.

**The repository config wins.** An `abap2ui5lint.jsonc` in the repo is what the
CLI and the Action check against, so it overrides the VS Code settings wherever
it says something; the settings fill in the rest. The output channel names the
file the current values came from — the first place to look when the editor and
CI disagree. The config file itself is schema-checked as you edit it, and a
`baseline` it names is applied here as well, so the Problems panel shows only
what is *new*.

**When the editor and CI may differ, you are told.** When the project's own
linter — installed in `node_modules`, declared in `package.json` or named in a
workflow under `.github/workflows/` — is another release than the one the
extension bundles, one notice per workspace says so, because CI may then report
other findings; *Don't Show Again* remembers the answer. An open
`abaplint.jsonc` whose abap2UI5 pin is below the release the bundled linter
assumes gets a warning on its `branch` line.

**The findings view.** The Problems panel answers *what is wrong in this file*.
The **Findings** view in the abap2UI5 activity bar answers the other question —
*what is wrong in this repository* — by grouping the same findings under the
**rule** that produced them, worst first. Twelve `unknown-binding-path` across
three classes are one decision; per file they look like twelve unrelated
problems.

## Writing the view

The extension knows the whole UI5 API and the model your class derives, so it
can help while the chain is being written rather than after it:

- **Completion** for control names in `ele( )` / `tag( )` (resolved through the
  namespace in play), for the members of exactly that control in the `a( )`
  chained to it, and for the values an enum property accepts.
- **Binding paths complete too.** Typing `{` offers the paths the derived model
  actually has — the same model the `unknown-binding-path` rule checks against,
  so what is offered is exactly what will not squiggle afterwards. Inside an
  aggregation template the fields of the bound row come first.
- **`client->` completes and explains itself** — every `z2ui5_if_client` method,
  with the full ABAP signature and documentation on hover.
- **Hover** adds a member's type, the UI5 version it appeared in, its
  deprecation and a link to the UI5 API reference. On a binding path it says
  what the model resolves it to — a field, a structure, a table, or **missing**.
- **Format Document** repairs a builder chain: a child one step under its
  parent, an attribute one step under its element, an `end( )` in the column of
  the `ele( )` it closes. Deliberately conservative — only builder-verb lines
  inside a chain are touched.
- **Emmet for chains** — `Page>content>Button*3`, then *"Expand Abbreviation to
  a Chain"*, and the chain that builds it is written in the house layout.
  `#id`, `[attr=value]` and `{text}` work as in Emmet.
- **Extract to View Method** — a real screen is one very long statement. Put the
  cursor on the `)->ele( )` that should start a new method and name it. The tail
  becomes a helper method that takes the builder handle. The declaration is
  written into the class, and the call stays where the tail was. It extracts a
  *tail* and refuses rather than guesses.
- **Convert XML View to Builder Chain** — paste a UI5 demo kit sample (or any
  view XML) and get the builder chain out, in the corpus style. What the
  builder cannot express is listed as `TODO` comments rather than dropped
  silently. Porting a sample starts with paste instead of transcription.
- **Control Properties** — the view beside the preview shows the control under
  the cursor as a form, and every change is an ordinary text edit of the
  `a( )` calls. It also **binds** a property to a public attribute of the
  class: only attributes whose type fits are offered (a boolean property
  `abap_bool`-like ones, an aggregation tables), written as
  `client->_bind( … )`. *Add handler…* **wires** an event: it writes
  `client->_event( … )` and the `WHEN` branch in the class's
  `CASE client->get_event( )`. *Add child* puts a control into one of the
  control's aggregations, in the chain's house layout. Properties, events and
  controls newer than your UI5 floor are grayed out with their `@since`. An
  attribute whose type cannot be resolved (a data element, `LIKE`) is listed
  but not offered, and *Add child* refuses, with the reason, a chain with
  comments in it.
- **Snippets** for the everyday shapes: `z2ui5app`, `z2ui5main`, `z2ui5ele`,
  `z2ui5button`, `z2ui5table`, `z2ui5event`, `z2ui5popup`, `z2ui5navto` and
  more.
- **Inline annotations** — the finding at the end of its line, the UI5 `@since`
  of what you are writing (warned when it is above your floor), and what a
  `PUBLIC` attribute costs per roundtrip. Each can be switched off.

### Seeing the view and the structure

- **Show Reconstructed XML View** opens the XML the builder calls actually
  produce, live beside the class and following the editor the way the Markdown
  preview does. The findings are mirrored onto the XML lines they concern, and
  **Go to Definition** on any line jumps back to the builder call that produced
  it.
- **Preview View (No System)** renders the view and shows the **picture** — no
  system, no activation, no launch URL. It is the render gate turned around: the
  view is kept standing and photographed instead of thrown away. A
  `<class>.mock.json` next to the source fills the tables a `SELECT` would fill,
  and the caption always says which model was used. A comma-separated viewport
  list renders a device matrix in one browser session. *Compare with HEAD* puts
  the committed version beside the working tree. That answers what no linter
  can: *did my change do what I meant to the view?*
- **Live Preview (No System)** is the same picture while you type: it renders
  again after a short pause in typing and keeps the last picture when a
  render fails. Pick one device or compare three side by side. *Edit Preview
  Data* opens the mock file, or writes a skeleton for it, and the preview
  follows the JSON before you save. With the render gate installed the
  picture is clickable: select a control to jump to its builder call, and
  move the cursor in the source to highlight the control. An explicit `id`
  gives the most reliable match. Events do not run here — that is F9.
- **Explore UI5 Controls** searches the bundled UI5 API. It marks controls
  newer than your UI5 floor and offers the API documentation, a preview and
  the builder call, inserted at the cursor. Some controls only render inside
  a specific parent or with a binding.
- **Outline and navigation** — the Outline pane shows the `ele( )`/`tag( )`
  hierarchy as a tree. Go to Definition jumps between `client->_event( 'GO' )`
  and the `WHEN 'GO'` that handles it, in both directions. On a binding path it
  jumps to the `TYPES` field that declares it.
- **F2 renames the strings an app is wired together with.** An abap2UI5 app ties
  its two halves together with literals, and nothing connects the two ends. So
  renaming one normally means a text search, and a missed occurrence gives no
  error. F2 takes an event, a control id (with every wire addressing it) or a
  bound attribute (`mv_title` and `{/MV_TITLE}` together) all at once. Position
  decides what a literal is, never its text. **Shift+F12** (Find All
  References) lists the same places — exactly what F2 would rename, in the same
  class. Anywhere else the extension answers nothing, so the ABAP extension's
  own references are not affected.
- **App navigation map** — every `z2ui5_if_app` class in the workspace and each
  `nav_app_call( )` between them, as a clickable graph.
- **The apps of this workspace** — the **Apps** view in the abap2UI5 activity
  bar, listing every app class with run, preview and check on it.
- **Show Examples for this Control** — put the cursor on an `ele( )` call and
  the [sample catalog](https://abap2ui5.github.io/samples-site/) is
  searched for working uses of that control, richest first, opening at the line.
  It reads the catalogs from `abap2ui5.mcp.reposRoot`, so it needs those
  checkouts.

### Starting from a template

*"New App from Template"* is a gallery rather than one skeleton — empty view,
list, form, master & detail, popup — and every template ships linter-clean.
*"New Project from Template"* puts the same into an empty folder together with
everything that makes it a project: app-template's `abaplint.jsonc` and
`abap2ui5lint.jsonc`, its `AGENTS.md`, the CI workflow running both checks, and
the abapGit files. See [Working Off-Stack](/advanced/working_off_stack) for
what that project then looks like.

### To the browser tools and back

*"Open in Browser Playground"* and *"Open in Layout Editor"* — in the editor
title's `…` menu and the editor's abap2UI5 context menu on a `.clas.abap`, on
the desktop and on vscode.dev — open the class in the
[playground](https://abap2ui5.github.io/browser-playground/){target="_self"},
with its `locals_def`, `locals_imp` and `testclasses` includes beside it, or in
the
[layout editor](https://abap2ui5.github.io/browser-layout-editor/){target="_self"}.
*"Copy Share Link"* puts the playground link in the clipboard. The other
direction is a link too: `vscode://abap2ui5.abap2ui5/open?code=…` (or
`?src=<raw GitHub URL>`) opens a class unsaved, ready for F9 — the link the
browser tools' *Open in… ▸ VS Code* writes.

The source travels in the link itself. It is read in the browser and sent to no
server, but it lands in the browser's history, so the first open asks
(`abap2ui5.browserTools.confirm`, User settings only; *Copy Share Link* never
asks). A link longer than 32,000 characters is never cut: when GitHub serves the
class exactly as it is in the editor (pushed, public, unchanged), the tool
fetches it from there, otherwise the command says why and stops. A class with a
namespace (`/ns/cl_x`) opens in the layout editor only, and on Windows a link
over 2,000 characters is offered for the clipboard first.

### Migrating a classic report

*"Migrate Classic Report to abap2UI5"* (Command Palette, or the context menu of
a `*.prog.abap`) runs report2UI5, the converter described on
[Migrating Classic Reports](/advanced/report_migration). It writes the class in
abapGit format, opens it beside its migration report and puts every statement
it refuses into Problems, on its line in the report. The converter is not on npm
and needs no checkout: *"Install Report Converter"*, which the migrate command
offers the first time, downloads it at the abap-cloud-gui commit the extension
release pins into the extension's storage (about 2 MB). Each file is checked
against its recorded size and SHA-256, each parser package against the integrity
its lock file records. A checkout of your own (`abap2ui5.report2cloud.path`,
`ABAP_CLOUD_GUI_HOME`, or one under `abap2ui5.mcp.reposRoot`) still wins.
Nothing is downloaded or run in Restricted Mode, and a class name with a
namespace is not offered. Desktop only.

## For AI agents

The extension registers the [abap2UI5 MCP server](/advanced/mcp_server) for
every MCP client in the window: Copilot agent mode, Claude Code, anything else
speaking MCP. So an agent working in your editor can check and run an app
without a system and without any separate configuration. That is step 1 of
[AI Setup: The Recommended Path](/advanced/ai_path). Point
`abap2ui5.mcp.reposRoot` at the folder holding the checkouts and the extension
passes the paths through.

It adds a **second** server of its own for the half the MCP server deliberately
does not have: your configured **systems**.

| MCP tool | What the agent gets |
| --- | --- |
| `list_systems` | The configured launch systems and which one is active |
| `search_apps` | Class names on the system, via the ADT quick search |
| `run_app_on_system` | The app rendered **on the real system**, headless, as a screenshot. Refused on a system marked `"role": "production"` |
| `get_activation_result` | The last Push and Activate outcome per class in this window — yours or an agent's — with every activation message, file and line, as Problems shows it. Read-only |
| `push_and_activate` | Pushes class files on disk to the active system and activates them: your Push and Activate |
| `run_workspace_unit_tests` | The ABAP Unit tests of one class or of `src/`, run without a system through the Testing view's runner, per method with status, message, file and line |

The editor's own chat gets three read-only tools for what only the window
knows (`abap2ui5.chatTools`): the findings of a document as the Problems panel
shows them, the XML view reconstructed from an app class, and the model of the
running app. They need no MCP client.

Every prompt — system pick, credentials — stays an ordinary VS Code dialog the
agent never sees. The names keep the two apart: the abap2UI5 server's `run_app`
builds and boots the transpiled sandbox, this one runs a class on a system.

### Operating an app on the system

The same server gets the four app tools of the
[MCP server](/advanced/mcp_server) — `app_list`, `app_start`, `app_describe` and
`app_act` — on your real system. An agent reads the app's screen as an *agent
snapshot*: its fields and values, its actions, tables and messages. It fills
fields by model path or label and fires events by name, over the abap2UI5 JSON
protocol. It needs no browser and no screenshot. An act on something that is not
on the screen is refused, and the refusal names what is on the screen.
[Agent-Operable Apps](/advanced/agents) describes the snapshot and the tools.

They run through the proxy on the active system **as you**, and an event may
save, post or delete data. So they do nothing until you set
`abap2ui5.agent.enableAppTools` — in your **User** settings, which a workspace
cannot change. Until then they stay listed and tell the agent how to switch
them on, without contacting the system. The launch URL has to carry the class
as a query parameter (`…?app_start={class}`), and the tools never switch the
active system on their own. While `abap2ui5.agent.confirmActions` is on (the
default, also User settings only), every event and the first `app_start` of a
class open a dialog naming the system, the class, the event and the values sent:
*Allow*, *Allow for This Session* or *Deny*. Deny, or no answer within two
minutes, sends nothing.

### The back channel: activation, push, unit tests

An agent that writes code needs to hear what the system and the tests say about
it, so the same server answers with the outcome of a Push and Activate and of a
unit test run. `push_and_activate` is your Push and Activate, questions
included: the first push of a class, every later one while
`abap2ui5.agent.confirmActions` is on, a push over a change made on the server
and the transport request all go to **you** in a dialog, never to the agent. It
is off until you set `abap2ui5.agent.enablePush` in your **User** settings —
allowing the app tools does not allow an agent to write code. Restricted Mode, a
production system, a file outside the workspace and a class with unsaved
changes in the editor are refused before anything is asked or sent. The
activation messages of an agent's push appear in Problems like your own.
`run_workspace_unit_tests` runs on this machine, so it is refused in Restricted
Mode, and like the Testing view it reports the methods after the first failure
as skipped.

## In the browser

The extension ships a web bundle, so it also runs in
[vscode.dev](https://vscode.dev), github.dev and browser-based SAP Business
Application Studio. Everything that needs no process and no socket works there:

- completion and hover
- the property gate, live while typing
- the reconstructed XML view
- the outline and event navigation
- *Convert XML View to Builder Chain*
- the snippets and the whole template gallery
- the Control Properties view, the navigation map, the findings view and the
  workspace-wide check
- *Open in Browser Playground*, *Open in Layout Editor* and *Copy Share Link*

The repository's `abap2ui5lint.jsonc` is honored there too, so vscode.dev agrees
with CI.

These features are desktop-only and hidden from the palette on the web:

- the embedded preview with its proxy, traffic log, roundtrip replay,
  screenshot and pin
- Ctrl+F3 activation, Push and Activate and the ADT integration
- the Local (transpiled) profile, its debugger and the unit tests
- the render gate
- the fix-all commands, per file and for the workspace
- the report migration
- the MCP servers

## The settings worth knowing

| Setting | Default | Meaning |
| --- | --- | --- |
| `abap2ui5.launchUrlTemplate` | – | URL template used to launch an app, `{class}` as the placeholder |
| `abap2ui5.systems` | `[]` | Named launch profiles, for more than one system, each with its `auth` and optionally `"role": "production"` |
| `abap2ui5.openMode` | `tab` | `tab`, `panel` or `external` |
| `abap2ui5.reloadOn` | `activation` | When the preview reloads: `activation`, `save` or `never` |
| `abap2ui5.viewCheck.minUi5` | `1.71` | The UI5 version your system runs |
| `abap2ui5.viewCheck.distribution` | *(not decided)* | Which distribution the system serves — `sapui5` or `openui5`; undecided, a control from a SAPUI5-only library is a hint |
| `abap2ui5.viewCheck.live` | `true` | Run the property gate while typing |
| `abap2ui5.viewCheck.render` | `false` | Also run the headless render gate |
| `abap2ui5.viewCheck.showUnread` | `true` | Mark what the view checker could not read, as `abap2UI5(unread)` |
| `abap2ui5.viewPreview.theme` | `sap_horizon` | Theme the systemless preview renders in |
| `abap2ui5.viewPreview.viewport` | `1280x900` | Viewport(s); a comma-separated list is a device matrix |
| `abap2ui5.inlineFindings` | `problems` | The finding at the end of its line: `problems`, `all` or `off` |
| `abap2ui5.mcp.reposRoot` | – | Folder holding the `abap2UI5` / `samples-controls` / `linter` / `mcp-server` checkouts |
| `abap2ui5.agent.enableAppTools` | `false` | Allow the system server's app tools to operate apps on the real system, as you — User settings only |
| `abap2ui5.agent.confirmActions` | `true` | Ask before every acting step of an agent on the system — User settings only |
| `abap2ui5.agent.enablePush` | `false` | Allow an agent's `push_and_activate` — User settings only |
| `abap2ui5.browserTools.confirm` | `true` | Ask before a class's source goes into a browser tool's link — User settings only |

Every command is in the Command Palette (`Ctrl/Cmd + Shift + P`) under
*abap2UI5*; the full
[command](https://github.com/abap2UI5/vscode-extension/blob/main/docs/commands.md)
and
[settings](https://github.com/abap2UI5/vscode-extension/blob/main/docs/settings.md)
tables are in the extension's repository (the Settings editor groups the
settings under *abap2UI5* into Systems, Running an App, View Check, Editor,
AI Agents and Tools), and
[what has not been confirmed on a real system yet](https://github.com/abap2UI5/vscode-extension/blob/main/docs/verification.md)
is listed beside them.

## Next Steps

- [abap2UI5 linter](/advanced/linter) — the checks behind the editor diagnostics
- [MCP Server](/advanced/mcp_server) — the systemless loop the extension
  registers for agents
- [Agent-Operable Apps](/advanced/agents) — the app tools, the snapshot they
  answer with, and the endpoint for production
- [Working Off-Stack](/advanced/working_off_stack) — the project the template
  gallery writes
