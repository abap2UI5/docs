---
outline: [2, 4]
description: AI agents operating abap2UI5 apps - four tools read an app's screen as data, fill its fields and fire its events over the app's own JSON protocol. They run in the MCP server, in the VS Code extension, as an ABAP endpoint in the system and in a CAP server with cap2UI5.
---
# Agent-Operable Apps

::: info Where it is released
The four tools ship in the [MCP server](/advanced/mcp_server) since
`@abap2ui5/mcp-server` 1.0.0, in the [VS Code extension](/advanced/vscode)
since 0.31.0 and in cap2UI5 since 0.5.0 (from 0.9.0 on as the package
`@cap2ui5/agent`). The agent add-on, abap2UI5-addons/mcp-app-endpoint, is
experimental: you install it from a branch, and its API may still change
before 1.0. Its CHANGELOG says when it does.
:::

Four tools — `app_list`, `app_start`, `app_describe` and `app_act` — let an AI
agent operate an abap2UI5 app. The agent reads the screen as structured data,
fills fields by model path or label and fires events by name. It needs no
browser and no screenshot, and the app needs no second API.

The tools take the browser's part in the roundtrip: they send what was typed
and the name of the event, and get back a view, a model and messages. An agent
can do what the app lets a user do on a screen, through the app's own `main( )`,
and nothing more. [What the snapshot cannot see](#what-the-snapshot-cannot-see)
lists what it cannot operate.

## Who Reads What

- **You set an agent up:** pick the place in the table below and read its
  section.
- **You build a client:** [the snapshot](#what-an-agent-sees-the-snapshot),
  [the four tools](#the-four-tools) and
  [their limits](#what-the-snapshot-cannot-see).

*The agent add-on* on this page is the ABAP add-on in the SAP system; its
repository is named mcp-app-endpoint.

## Four Places, One Set of Tools

| Where | Runs against | What it is for |
| --- | --- | --- |
| [MCP server](#while-developing-the-mcp-server) | the local, transpiled sandbox — no SAP system | trying out the app you are writing |
| [VS Code extension](#on-your-system-from-vs-code) | your configured system, through the extension's proxy, as you | trying the app on real data from the editor |
| [Agent add-on](#in-production-the-agent-add-on) | an MCP endpoint inside the SAP system, as the logged-on user | agents operating apps for their users |
| [cap2UI5](#the-fourth-implementation-cap) | an MCP endpoint inside a CAP server, as the CAP user | agents operating the apps of a CAP project |

## What an agent sees: the snapshot

`app_start`, `app_describe` and `app_act` answer with an **agent snapshot**, one
JSON document describing the current screen. All four implementations produce
the same shape (version 1), derived from the view XML of every open view and its
model:

```json
{
  "snapshotVersion": 1,
  "session": "B9D27C42CDAB45558097FD6F95E77BAD",
  "app": "Z2UI5_CL_SMP_APP_009",
  "title": "abap2UI5 - Value Help",
  "layer": "popup",
  "fields": [],
  "actions": [
    { "id": "a1", "event": "POPUP_TABLE_VALUE_CONTINUE", "args": [], "label": "continue",
      "control": "sap.m.Button", "trigger": "press", "enabled": true, "scope": "screen", "layer": "popup" }
  ],
  "tables": [
    { "id": "t1", "path": "/T_SUGGESTION_SEL", "name": "T_SUGGESTION_SEL", "label": "T_SUGGESTION_SEL",
      "control": "sap.m.Table", "columns": [ { "name": "VALUE", "label": "Color" }, { "name": "DESCR", "label": "Description" } ],
      "rowCount": 6, "rows": [ { "VALUE": "GREEN", "DESCR": "this is the color Green", "SELKZ": false } ],
      "truncated": true, "selectionMode": "Single", "editableCells": ["SELKZ"], "layer": "popup", "selectionField": "SELKZ" }
  ],
  "messages": [],
  "texts": [],
  "unsupported": []
}
```

| Key | What it holds |
| --- | --- |
| `session` | the draft id to continue with — the argument of the next call |
| `layer` | the topmost open layer: `main`, `popup` or `popover` |
| `fields` | every input-like control bound to the model: path, label, kind (`text`, `number`, `date`, `boolean`, `choice`, …), current value, the allowed values of a choice, `required`, `editable` |
| `actions` | every event wire on a visible control: the event name, its arguments, a label, the UI5 trigger, `enabled`, and whether it belongs to a table row |
| `tables` | columns, the first rows, the selection mode, the editable cells — and the row property a selection writes to. A `SelectDialog` or `TableSelectDialog` is a table too |
| `messages` | toasts, message boxes, message strips, the value states of fields, the app's message table and the items of a `MessagePopover` or `MessageView` |
| `texts` | some static text on the screen, for context |
| `unsupported` | what the snapshot saw and cannot describe, such as a custom control |
| `pending` | values set without an event, not sent yet |

- A dynamic event argument is a descriptor the client fills in at act time:
  `$row:NAME` is the field of the row the action is fired on, `$model:/PATH` a
  value of the model.
- The ids (`f1`, `a1`, `t1`) are stable within one snapshot only.
- New keys and values can arrive within version 1, so a client ignores a key it
  does not know. A renamed or removed key, or a changed meaning, raises the
  version.
- While a popup is open, only the popup is described. Beside an open popover,
  the page stays described.

## The four tools

| Tool | Input | Answer |
| --- | --- | --- |
| `app_list` | `filter` | the app classes that can be started |
| `app_start` | `app`, `values`, `max_rows` | the first snapshot of the app |
| `app_describe` | `session`, `max_rows` | the current snapshot, from memory — nothing is sent |
| `app_act` | `session`, `values`, `event`, `args`, `row`, `max_rows` | the next snapshot |

Required are `app` for `app_start` and `session` for the last two.

- `session` is the one from the latest answer. An event gives the session a new
  draft id, and an older one is refused.
- `values` are keyed by field id, model path or name, or by table cell as
  `"<table>/<row>/<COLUMN>"`. To select a table row, set its selection field.
- `event` is an event name or an action id. Without one the `values` stay
  **pending**, like typing in a browser; with one they go out as the model delta
  the UI5 frontend would send.
- `row` counts from 0.
- `max_rows` is the number of rows a table shows, 20 by default and at most 200.
  `rowCount` says how many there are.

**Picking from a selection dialog.** The `confirm` of a `SelectDialog` or a
`TableSelectDialog` is a row action of its table. `app_act({ event, row })`
picks that row like a click:

- It sets the row's selection field (in single select it clears the others) and
  sends that as the model delta.
- It fills the event parameters `selectedItem`, `selectedItems` and
  `selectedContexts` from the selected rows.

**Row parameters of other events** are filled the same way, for example
`listItem` of an `itemPress`, or `rowIndex` and `rowContext` of a grid table's
`rowSelectionChange`. This works for the usual shapes
(`.getBindingContext().getProperty('NAME')`, `.getCells()[0].getText()`, …). For
a parameter the client cannot compute, the act is refused with the name of the
argument, and the agent passes it in `args`.

**Reading a message list.** The items of a `MessagePopover` or a `MessageView`
are in `messages`, with `source` `popover` or `messageview` and their subtitle
and description where they have one. They are listed whether the popover is open
or not.

**Everything is validated against the current screen before anything is
sent.** A refusal names what is wrong and what *is* allowed, and a refused act
changes nothing. Refused are, among others:

- an event that is not on the screen, or whose control is disabled
- an action that the `values` of the same call hide or disable
- a field that is not editable, or a choice outside its values
- a row action without its `row`
- the page's controls while a popup is open

The events `@CLOSE_POPUP` and `@CLOSE_POPOVER` close a dialog the way the
browser closes it, without a roundtrip.

A short session against the value-help sample of abap2UI5/samples:

```text
app_start { app: "z2ui5_cl_smp_app_009" }
  -> fields f1..f5 (f3 "Input with value", /S_SCREEN/COLOR_02, text, ""),
     actions a1 POPUP_TABLE_VALUE (valueHelpRequest of f3), ..., a5 BUTTON_SEND
app_act { session, values: { f4: "Smith" }, event: "POPUP_TABLE_VALUE" }
  -> layer "popup", table t1 /T_SUGGESTION_SEL (6 rows, Single, editableCells [SELKZ]),
     action a1 POPUP_TABLE_VALUE_CONTINUE
app_act { session, values: { "/T_SUGGESTION_SEL/2/SELKZ": true }, event: "POPUP_TABLE_VALUE_CONTINUE" }
  -> layer "main", f3 = "BLACK", f4 = "Smith", message { toast, "value selected" }
```

The pick, against a value help built as a `SelectDialog` whose `confirm`
hands the title of the picked item back to the app:

```xml
<SelectDialog items="{/T_PARTNER}"
    confirm=".eB(['VH_CONFIRM'], ${$parameters>/selectedItem}.getTitle())">
    <StandardListItem title="{NAME}" />
</SelectDialog>
```

In the snapshot that dialog is the table `t1` (`control` `sap.m.SelectDialog`,
`selectionMode` `Single`) and `VH_CONFIRM` is a row action of it.
`app_act { session, event: "VH_CONFIRM", row: 2 }` sends the event with the
`NAME` of the third row as its argument, as the browser does when that row is
clicked.

The full reference is
[`docs/agent-snapshot.md`](https://github.com/abap2UI5/mcp-server/blob/6bd3cc3a79e99f8027fb0b62cc968f4161bf1118/docs/agent-snapshot.md)
in the MCP server's repository, at the commit this page was written against. The
MCP server, the VS Code extension and cap2UI5 run that repository's own code;
the agent add-on derives the same snapshot in ABAP.

## While developing: the MCP server

The [MCP server](/advanced/mcp_server) runs the four tools against its local
backend: the framework transpiled to Node, with your deployed apps on top. They
need a `build_backend` first, but no browser (Level 3 of
[the setup](/advanced/mcp_server#setting-it-up)). `app_list` lists the deployed
apps and the framework's own; an app deployed after the last build is listed
after the next one.

`app_start` and `app_act` show what an event *does*: the model, the messages,
the next screen. For what only a rendered page shows, the server has
[`interact_app`](/advanced/mcp_server#the-tools).

## On your system from VS Code

The [VS Code extension](/advanced/vscode#for-ai-agents) has the same four tools
for your configured systems. On a real system they **act for real, as you**: an
event may save, post or delete data.

They are off until you set `abap2ui5.agent.enableAppTools` in your **User**
settings; until then they stay listed and answer with how to switch them on.
[VS Code Extension](/advanced/vscode#operating-an-app-on-the-system) has the
confirmation dialogs, the form of the launch URL and what is refused on a
production system. What differs from the sandbox:

- The tools work on the system *Select System* made active, through the same
  proxy and credentials as the preview. The requests show in its traffic log.
- The optional `system` argument must name the active system. A session refuses
  to continue once another system is active.
- `app_list` is a name search over ADT: `filter` is the start of the class
  name (default `Z`), and it returns at most 50. Whether a class implements
  `z2ui5_if_app` is not checked.
- A class in a namespace (`/ns/cl_app`) starts too.

## In production: the agent add-on

[**abap2UI5-addons/mcp-app-endpoint**](https://github.com/abap2UI5-addons/mcp-app-endpoint)
puts an MCP endpoint into the SAP system, written in ABAP. Any MCP client that
connects to a remote server over HTTP calls `/sap/bc/z2ui5_agent`, and the
endpoint operates the app inside the system as the user who logged on.

Status: experimental. It was pulled into a 7.5x on-premise system and has not
yet run in production. Its ABAP Cloud setup is written down but marked *to
verify on your system*.

Between two calls a session lives as the abap2UI5
[app draft](/get_started/glossary) plus one row with what a browser would
remember: the views of the open layers and the pending values.

### Installing and enabling it

Install with abapGit, in this order: the framework,
[abap2UI5/headless-frontend](https://github.com/abap2UI5/headless-frontend), and
the add-on from the branch of your platform:

- `standard` is for Standard ABAP from 7.50 and brings the ICF node.
- `cloud` is for ABAP Cloud; there you create an HTTP service and a
  communication arrangement in ADT.

The endpoint is **disabled** after installation. To switch it on:

1. Add the first agent administrator once, as a developer in the system:
   `z2ui5_cl_agent_settings=>admin_add( '<USER>' )`, from a console class or
   the class test in SE24. You add further administrators in the settings app.
2. Open the settings app `?app_start=z2ui5_cl_agent_app_admin` and switch
   *Agents may operate apps* on. Here you also allow or deny app classes,
   classify events, mark sensitive fields, set the handover page and clean up
   the audit log. `?app_start=z2ui5_cl_agent_app_audit` shows that log.
3. Activate the ICF node `/sap/bc/z2ui5_agent` in SICF and check its logon
   procedure (on ABAP Cloud: expose the HTTP service).
4. Opt your apps in — nothing is reachable before that.

### Opting an app in

An app opts in by implementing `z2ui5_if_agent_app` next to `z2ui5_if_app`.
Its one method, `describe( )`, says what the app is and which events an agent
must not fire on its own:

<!-- playground: no Run button — z2ui5_if_agent_app lives in abap2UI5-addons, which the playground does not carry -->
```abap
CLASS zcl_sales_order_app DEFINITION PUBLIC FINAL CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    INTERFACES z2ui5_if_agent_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.


CLASS zcl_sales_order_app IMPLEMENTATION.

  METHOD z2ui5_if_agent_app~describe.

    result-description = `Create and change sales orders`.
    result-t_event = VALUE #( ( event = `DELETE*` policy = z2ui5_if_agent_app=>cs_policy-forbidden )
                              ( event = `POST`    policy = z2ui5_if_agent_app=>cs_policy-confirm ) ).
    result-t_sensitive = VALUE #( ( `/MS_PARTNER/IBAN` ) ).

  ENDMETHOD.

  METHOD z2ui5_if_app~main.

    " the app itself, unchanged

  ENDMETHOD.

ENDCLASS.
```

- An empty `describe( )` allows every event.
- **Every app on the way has to opt in.** When an opted-in app calls another
  app with `nav_app_call( )`, the events of that app are forbidden until it opts
  in too or an administrator allows its class. That includes a popup of the
  ui-toolkit add-on; a pattern such as `Z2UI5_CL_UTK_POP_*` works.
- Event names may be patterns (`DELETE*`, `*_POST`). The first matching rule
  decides, and `default_policy` covers the events no rule matches; empty, it
  allows them.
- `t_sensitive` lists model paths or names, or patterns such as `*IBAN*`, whose
  values the audit log masks.
- `describe( )` runs on a fresh instance of the class, so it cannot answer for
  a state of the running app.
- An administrator can allow classes that do not implement the interface, deny
  classes that do, and classify events on top of what the app says; the
  stricter verdict wins.
- The add-on's own apps are never reachable by an agent.

### Allowed, confirm, forbidden

| Policy | What an agent may do |
| --- | --- |
| `allowed` | fire the event like a user pressing the button |
| `confirm` | nothing — only a human may fire it, and the screen is handed over |
| `forbidden` | nothing — the event is refused |

**The handover.** When an agent tries a `confirm` event, `app_act` refuses and
answers with the abap2UI5 URL of the session's draft, such as
`/sap/bc/z2ui5#/app/ZCL_SALES_ORDER_APP/8F3A…`. The agent passes the URL to its
user, who opens it in the browser, checks the state the agent prepared and
presses the button. Two things are not in the draft: values still pending, which
the refusal lists, and an open dialog, so the app shows its main view.

### Security model

- **Disabled by default**, and only opted-in or explicitly allowed apps can be
  listed or started.
- **The real SAP user, always.** Authentication is the logon of the HTTP
  request — Basic, OAuth, certificates, principal propagation. The app runs as
  that user, with its own validation and `AUTHORITY-CHECK`s, so an agent can
  never do what its user could not do in the browser.
- **Sessions belong to their user** and expire with their draft. Until then
  the table `Z2UI5_T_16` holds the app's data, password inputs included; the
  next agent call or the clean-up in the settings app deletes expired rows.
- **Every call is audited**: user, session, app, operation, event, arguments
  (masked for password inputs and sensitive fields), outcome, and the MCP
  client's name and version. Users see their own entries, administrators
  everybody's, and the [Admin Cockpit](/configuration/monitoring#agents) sums
  them up per day, app and client.
- **A foreign web page cannot drive it** with the user's single sign-on
  cookies: a request with an `Origin` of another host is refused, and only
  `Content-Type: application/json` is accepted.

### Connecting a client

With Claude Code:

```sh
claude mcp add --transport http abap2ui5-agent https://host:44300/sap/bc/z2ui5_agent \
  --header "Authorization: Basic $(printf '%s' 'USER:PASSWORD' | base64)"
```

Add `?sap-client=<client>` to the URL when the logon needs it. On ABAP Cloud
the URL is the one of your HTTP service.

Prefer a token over a password where your system issues one:
`--header "Authorization: Bearer <token>"`. Pass it as a header, not through the
client's OAuth flow: SAP systems do not implement MCP's own authorization
discovery. Then ask the agent to call `app_list`.

### Limits of the add-on

- **Stateful apps** (`client->set_session_stateful( )`) cannot be operated.
  `app_start` refuses them, and an app that switches to a stateful session
  midway ends the session.
- **Event arguments travel as text** — `args` and the row arguments of a row
  action: a boolean as `X` or blank, an object or array as its JSON. Field
  values go out typed, as the browser sends them.
- Labels, texts and messages are what the app wrote, in the user's logon
  language.

## The fourth implementation: CAP

[cap2UI5](https://cap2ui5.github.io/docs/) runs abap2UI5 inside a CAP server,
with CAP's users and CAP's database. Its package `@cap2ui5/agent` serves the
same four tools: an MCP endpoint over HTTP, at `/rest/root/z2ui5/mcp` beside
the app route. The agent acts as the CAP user who called, with that user's
drafts and roles, without a technical user.

### Switching it on

The endpoint is **off** until the project has the package and switches it on.
Before 0.9.0 `@cap2ui5/cds-plugin` contains the endpoint; from 0.9.0 on, add
the package in the same version as the plugin:

```sh
npm add @cap2ui5/agent
```

Then, in `package.json`:

```json
"cds": { "requires": { "cap2ui5": { "agent": true } } }
```

With the setting but without the package, the server does not start, and the
message names the package. Instead of `true`, an object configures the endpoint:

| Key under `agent` | Default | What it does |
| --- | --- | --- |
| `path` | `/rest/root/z2ui5/mcp` | where the endpoint answers |
| `apps` | none | apps the project opts in — names, or patterns with `*`; the way a transpiled ABAP app opts in |
| `confirm` | none | events an agent hands to a human: `"EVENT"` for every app, `"APP:EVENT"` for one, `*` as a wildcard |
| `forbidden` | none | events an agent never fires, written the same way |
| `retention` | `90` | days a row of the audit log is kept; `0` or `false` keeps every row |

A key the endpoint does not know, such as a misspelled `forbidden`, is refused
at start.

### Opting a CAP app in

A JavaScript app opts in where it is defined, with the `agent` option of
`defineApp`, and classifies its events there:

```js
defineApp("ZCL_JS_BOOKS", class { /* ... */ }, {
  agent: { description: "Search the bookshop's books", events: { ADD: "confirm", "DELETE*": "forbidden" } },
});
```

- `agent: true` opts in with every event allowed; `agent: false` keeps the app
  out whatever `apps` says, for an app that administers something.
- An event is `allowed`, `confirm` or `forbidden`, as in the
  [agent add-on](#allowed-confirm-forbidden).
- The stricter of the app's setting and the configuration's wins, so a project
  can tighten what an app allows but not loosen it.
- A setting `"APP:EVENT"` covers the app on the screen and the app the session
  was started with, so that app's rules also cover a popup it calls.
- An action classified `confirm` or `forbidden` carries `"policy"` in the
  snapshot.

### Security model of the CAP endpoint

- **Off by default**, and an app is reachable only when it opted in or the
  configuration names it.
- **The real user, always.** The endpoint runs behind CAP's middleware and
  the same `roles` guard as the roundtrip route: 401 for an anonymous caller,
  403 for a user without the role. It admits authenticated users only, even
  where `roles` lets anybody into the UI. The app's own checks see the caller.
- **`confirm` and `forbidden` events are never fired through the endpoint.** A
  `confirm` refusal answers the handover link,
  `<origin>/rest/root/z2ui5#/app/<APP>/<session>`. It works like
  [the one of the add-on](#allowed-confirm-forbidden); anybody but the same user
  gets a fresh app.
- **The policy binds the endpoint, not the credential.** An agent that can
  send other HTTP requests with the same credential reaches the app route
  itself, where every event is the user's.
- **Sessions belong to their user.** A session id of another user is unknown,
  like a missing one.
- **A foreign web page cannot drive it**: a request whose `Origin` names another
  host gets 403, and only `Content-Type: application/json` is read.

### The audit log

Every call writes a row to the CDS entity `cap2ui5.AgentLog`: time, user, the
MCP client's `User-Agent`, tool, app, the session in and out, event, arguments,
the outcome (`ok`, `refused`, `confirm`, `forbidden`, `error`) and the refusal.
The **values** an agent entered are never stored, only which fields it filled.

- **Table:** once the package is installed, the next `cds deploy` creates it,
  whether the endpoint is on or not.
- **Showing the log:** the entity is in no service. Expose it in one of your own
  with a `@restrict` such as `where: 'owner = $user'`.
- **Deleting rows:** an agent call deletes rows older than `retention` days, at
  most once an hour. To use a job of your own instead, set `retention` to `0`
  and call `purgeAgentLog({ days: 90 })` from `@cap2ui5/agent`.

### Sessions and restarts

A session is the app's draft, which expires as usual, plus what the server
remembers of the screen: the open views, the pending edits, the last answer. The
process keeps that memory for 20 sessions per user, and a restart loses it while
the drafts survive. A session the server no longer knows is **restored from its
draft**:

- `app_describe` answers the restored screen under a new session id.
- `app_act` sends nothing and names the new id, because the screen the agent
  chose its action on is gone.
- Edits pending before the restart are lost.
- Only the newest session of its line, with its draft not expired, is
  restored, and only for the user whose agent reached it.

### Connecting a client to CAP

```sh
claude mcp add --transport http bookshop http://localhost:4004/rest/root/z2ui5/mcp \
  --header "Authorization: Basic $(printf '%s' 'alice:' | base64)"
```

In production the header carries the token your identity provider issues
(XSUAA, IAS), as CAP does not implement MCP's own authorization discovery. The
package's [README](https://github.com/cap2UI5/cap2UI5/blob/v0.11.0/agent/README.md)
is the reference, at the release this page was written against.

## What the snapshot cannot see

Common to all four places. The snapshot does not contain:

- **Anything computed in the browser**: formatters, composite bindings and
  complex expression bindings.
- **Event parameters beyond the row parameters above.** A control-valued
  one, such as the `item` of a `MessagePopover`'s event, must be passed in
  `args`.
- **State that only the browser holds**: the open tab of an `IconTabBar`, a
  selection without a `selected` binding, the loaded page of a growing table.
- **Named models, element bindings and XML templating.** A message list
  bound to the `message` model is listed under `unsupported`.
- **Custom controls**: listed under `unsupported`, not described.
- **Frontend actions**, such as opening a new tab or copying to the
  clipboard: listed, never performed.
- **Nested tables, `MultiInput` tokens, file uploads, drag and drop.**

## Testing the roundtrip in ABAP

The engine under the add-on,
[abap2UI5/headless-frontend](https://github.com/abap2UI5/headless-frontend), can
also run a whole user session as an ABAP Unit test.
[Tooling](/advanced/tooling#_6-headless-frontend-a-user-session-as-an-abap-unit-test)
describes it, and [Step 12](/tutorials/step-12#testing-the-roundtrip) of the
walkthrough shows such a test.

## Next Steps

- [MCP Server](/advanced/mcp_server) — the sandbox the development tools run in
- [VS Code Extension](/advanced/vscode) — the system tools and the setting that
  allows them
- [AI Setup: The Recommended Path](/advanced/ai_path) — the setup for an
  agent that writes apps
- [Monitoring](/configuration/monitoring) — the same roundtrips, logged
- [cap2UI5](https://cap2ui5.github.io/docs/) — abap2UI5 in a CAP project
