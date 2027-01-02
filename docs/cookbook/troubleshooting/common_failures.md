---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_496
description: Why an abap2UI5 app fails, by symptom and by error text, and where to look. Among them an empty binding, a non-public attribute, malformed XML and a missing view_display.
---
# Common Failures

Not every problem raises an ABAP exception: many failures surface only in the browser or fail silently. The sections below cover the ten most common ones, each with its symptom and where to find the cause.

::: tip Developer Tools first
Press `Ctrl+F12` in the running app to open the built-in [Developer Tools](/configuration/debugging). Its **Error** and **Log** tabs (under **Problems**) and its **Request** and **Response** tabs (under **Roundtrips**) show most of what the browser-DevTools steps below look for, without leaving the app.
:::

## Binding-Path Mismatch

A `_bind` path does not resolve against the JSON model on the frontend. Typical causes: the public attribute was renamed, the data was never sent, or the path is mistyped. **No** ABAP exception is raised; the control renders empty or with a default value.

Where to look:
- **Developer Tools.** Under **View & Data**, the **Bindings** view of a slot lists the attributes the view binds that the model does not carry. Start here: UI5 itself usually logs nothing for a path it cannot resolve.
- **Network tab.** Inspect the abap2UI5 response payload of the roundtrip that sent the view — the JSON model is in it under `MODEL`. If the field is absent or named differently than your binding path, that is the cause. A later response carries the model only when a bound value changed.
- **ABAP side.** Nothing: the backend never learns that the binding failed. Before a run, the [linter](/advanced/linter) reports a hand-written path without a match (`unknown-binding-path`).

Binding silently drops the write-back when the path is invalid — your ABAP attribute keeps its old value after the next event. Check the attribute value in the debugger if data is not updating.

## Bound Attribute Not Public

`_bind( )` resolves attributes via dynamic `ASSIGN` and only sees the `PUBLIC SECTION`. Anything declared `PROTECTED` or `PRIVATE` — or a local variable — cannot be found, and the framework raises `z2ui5_cx_ui5_util_error` with

```
BINDING_ERROR - No class attribute for binding found -
Please check if the bound values are public attributes of your class
```

Nothing catches it on the way out, so the roundtrip answers 500 and the message lands in the error dialog. (A `_bind( val = … tab = … )` cell binding raises the same thing under `BINDING_ERROR_TAB_CELL_LEVEL`, with the row and the table it looked in.)

Where to look:
- **The error text itself.** Unlike a binding-path mismatch, this failure is reported by name.
- **Check the visibility of the attribute** in the class definition. Helper variables that never appear in a `_bind( )` call can stay private; anything you bind must move to `PUBLIC SECTION`.

See [App Structure → Bound Attributes Must Be Public](/cookbook/event_navigation/life_cycle#bound-attributes-must-be-public).

## Type Coercion Without an Explicit UI5 Type

ABAP and UI5 do not share a type system:

- a `d` field is sent as the ISO string `2024-01-15`, a `t` as `12:30:00` and a `timestamp` as `2024-01-15T12:30:00Z`
- packed numbers arrive as JSON numbers without locale formatting
- a flag declared as `c LENGTH 1` is sent as the string `"X"`
- only the boolean ABAP types (`abap_bool`, `abap_boolean`, `xsdboolean`, `flag`, `xfeld`) become a JSON `true` / `false`

The control renders the raw value, parses it wrong, or treats it as empty.

Where to look:
- **Symptom**: a `DatePicker` shows the date in the wrong pattern or ignores the locale. A `CheckBox` is always unchecked although the flag is `'X'`: the attribute is a `c LENGTH 1`, not `abap_bool`. Numeric inputs lose decimals or render with the wrong separator.
- **Fix**: type the flag `abap_bool` and bind it directly; attach a `sap.ui.model.type.Date` / `Float` / `Currency` to the binding where the locale or the pattern matters, or write a formatter.

See [Binding → Data-Type Mapping](/cookbook/model/binding#data-type-mapping) for the type-mapping table and [Formatter](/cookbook/model/formatter) for the patterns.

## Write-Back Through a Typed Formatter

When `_bind( )` is wrapped in a `parts: [ … ], type: 'sap.ui.model.type.…'` binding, the type owns both directions — display and parse. If the value the user types does not match the formatter's expectations (locale, pattern, decimals, currency code), UI5 raises a parse exception and drops the write-back on the frontend. The ABAP attribute keeps its old value, and the next event arrives with stale data.

Where to look:
- **The field itself.** UI5 marks it as invalid and shows the type's message, for example `Enter a valid date …`.
- **Fix**: verify that `formatOptions` and `constraints` cover both the display and the parse direction, and that every entry in `parts` uses `path = abap_true` so the raw model path is injected — not the full `{…}` binding string.

See [Formatter](/cookbook/model/formatter).

## Malformed XML

`z2ui5_cl_ui5_view_builder` produces XML; UI5 parses it on the frontend. A view it cannot build ends in the error dialog, and the message names the cause:

- **XML syntax error** in a hand-written XML string (unclosed tag, bad escape) — `XML parse Error for …`, with the reason and the line.
- **Unknown control or namespace** — `failed to load sap/m/NotAControl.js …`, or `openui5 SDK is loaded, module: … is not available in openui5`.
- **Wrong child type** — `"…" is not valid for aggregation "…" of …`. Where the aggregation accepts an interface, UI5 only logs this, and the layout comes out wrong without an error. See the warning on the [Building a View](/cookbook/view/definition) page.

ABAP notices none of these: `view_display( )` accepts any string, and the roundtrip answers 200. The view builder itself refuses only what it can see — an invalid XML name, a duplicate attribute, one `end( )` too many — with `VIEW_BUILDER_ERROR`. The [linter](/advanced/linter) finds the rest without a system.

## Forgotten `view_display( )` After a Structural Change

abap2UI5 does not re-render automatically. After `check_on_init( )`, after a navigation return, or whenever the **structure** of the view has to change (different controls, a new dialog, a switch between screens), the handler must call `client->view_display( view->stringify( ) )`. Skip the call and the frontend keeps the previous view tree — the new controls never reach the browser.

Where to look:
- **Symptom**: blank page on first load (the `check_on_init` branch is missing `view_display`), or a button that "does nothing visible" even though state changed and the handler ran.
- **ABAP debugger**: confirm the `ELSEIF client->check_on_event( ... )` branch executes. The bug is almost always a missing `view_display( )` call, not a wrong event.

See [App Structure → The View Is Only Sent When You Call `view_display`](/cookbook/event_navigation/life_cycle#the-view-is-only-sent-when-you-call-view-display).

## Re-Rendering on Every Event

The opposite mistake: calling `view_display( )` from every event handler, even when only model data changed. The XML is rebuilt and re-sent on every roundtrip, which causes:
- visible flicker on each click,
- lost scroll position in tables,
- lost focus and cursor position in inputs,
- slower responses on large views.

Rebuild only when the view structure changes. For pure state changes (an edit, a save, a row update, a popup close), change the public attribute and return — the framework compares the bound values before and after `main( )`, sends what changed, and the view rebinds.

See [App Structure → Lifecycle Pitfalls](/cookbook/event_navigation/life_cycle#lifecycle-pitfalls).

## Popup Not Destroyed

`client->popup_display( )` opens a dialog on top of the existing main view. The popup stays open until the handler that finishes the workflow (Save, Cancel, OK) calls `client->popup_destroy( )`. A roundtrip that only changes data leaves it where it is, and its modal layer keeps the page behind it out of reach. Unasked, it closes only when the user presses Escape, when a new `view_display( )` replaces the screen, or when the app calls or leaves another app.

Where to look:
- **Symptom**: the dialog is still open after Save or Cancel although the handler ran, and the page behind it cannot be clicked.
- **Pair every `popup_display( )` with an explicit `popup_destroy( )`** in **every** branch that ends the dialog — Save and Cancel both need it, not just the happy path.

See [Popup](/cookbook/popup_popover/popup) and the worked example in [the tutorial's Popups step](/tutorials/step-7).

## Event-Name Casing Mismatch

``client->check_on_event( `POST` )`` matches only if the XML fires the event with the exact same string — case included. Typical mistakes: ``press = client->_event( `post` )`` paired with ``ELSEIF client->check_on_event( `POST` )``, or stray whitespace from a string template. The branch is skipped, no handler runs, and the click appears to do nothing.

Where to look:
- **Browser network tab**: the request payload contains the event name as the browser sent it. Compare it character-for-character against the literal in your `check_on_event( )`.
- **Declare a constant per event name** in the class and reference it at both ends — typos then fail to compile instead of failing silently at runtime. `client->cs_event-*` are the frontend actions of `follow_up_action( )`, not names for your own events.

## State Lost Between Events

Between two events the app instance is serialized into the [app draft](/get_started/glossary), a record on the **server**, and read back on the next request; the browser only carries the draft id. **Attributes** of serializable types survive — at any visibility, `PROTECTED` and `PRIVATE` included. What does not survive is everything that is not an attribute or cannot be written: local variables, `DATA(...)` declarations inside an event handler, open database cursors, acquired locks, and `REF TO` references to non-serializable objects.

Where to look:
- **Symptom**: a value set in one event is empty on the next. A calculated value built up in `check_on_init` is gone by the time the user clicks. A singleton or "global" state appears to reset between roundtrips.
- **Fix**: move surviving state out of the method into an attribute with a concrete, serializable type — it does not have to be public for that; only `_bind( )` needs public. If serialization itself is the problem the roundtrip says so, with `APP_SERIALIZATION_ERROR`. For resources that must live server-side across events (file handles, persistent locks, expensive caches), see [Statefulness](/cookbook/expert_more/statefulness).
- **The app draft expires.** Four hours by default. The next click in an app left open longer ends in the dialog *Session expired - restart the app*. A bookmark or an app state link starts the app fresh, with a toast saying so.

## Error Index

The sections above start from a behavior — nothing renders, data does not
update. This index starts from a literal message, in the error dialog of a
failed roundtrip or in the browser console. Each entry names the cause and
where the fix is explained.

### `The app 'ZCL_...' does not exist in the system or does not implement z2ui5_if_app.`

The framework could not start the class named in `?app_start=` — a typo in
the URL, a class that exists but is not activated, or a class that does not
implement `z2ui5_if_app`. The roundtrip answers 500 and shows this message.
Fix the name, activate the class or add the interface; the
[Quickstart's verify step](/get_started/quickstart#_3-first-launch) covers the other
first-launch failures around it.

### `APP_START_ERROR - the app '...' could not be started.`

The class exists and implements `z2ui5_if_app`, but no instance could be
created: it is abstract, `CREATE PRIVATE`, or its constructor raised. The next
exception in the chain says which. An app needs a public constructor without
mandatory parameters.

### `Session expired - restart the app`

The [app draft](/get_started/glossary) the browser continued from is no longer
on the server: it expired (after four hours by default), was deleted, or
belongs to another user. The roundtrip answers 410 with
`NO_DRAFT_ENTRY_OF_PREVIOUS_REQUEST_FOUND`. Restart the app; what was entered
in the last step is lost. If it happens often, raise `draft_exp_time_in_hours`
in the [user exit](/advanced/extensibility/user_exits).

### `APP_STATE_RESTORE_ERROR - ... could not be restored`

The app draft is there but no longer fits the app, for example because the
class was changed while the app was open. Restart the app. The exception chain
names the cause.

### `VIEW_BUILDER_ERROR - ...`

The view builder refuses a call that could only give a broken view, and the
text names it:

- `'...' is not a valid XML name`
- `duplicate attribute '...' on element '...'`
- `end( ) past the root` — one `end( )` too many
- `a( n = '...' ) without a value`, or `with more than one of v, b and t`

### `BINDING_ERROR - No class attribute for binding found - Please check if the bound values are public attributes of your class`

A `_bind( )` on an attribute that is not in the `PUBLIC SECTION`, or on a
local variable. See
[Bound Attribute Not Public](#bound-attribute-not-public).

### `BINDING_ERROR_TAB_CELL_LEVEL - Row index out of range`

A cell binding, `client->_bind( val = … tab = … tab_index = … )`, names a
row the table does not have. Either the index is off (it is 1-based, like
every ABAP index), or the table was refilled or shortened after the index was
computed and before the view was built. Rebuild the view from the current
table state. Up to 1.153.0 an empty table does not raise this error.

### `BINDING_ERROR_TAB_CELL_LEVEL - No class attribute for binding found in row <n> of '<table>' - Please check if the bound values are public attributes of your class`

The same cell binding, but `val` is not a field of the row `tab_index` names.
The cell is found by **reference**, not by value, so the classic case is a
copy: a helper variable or a work area holding the same value instead of the
row's own component, `tab[ n ]-comp`. Bind the component of the table row
itself.

Two more texts carry the prefix `BINDING_ERROR_TAB_CELL_LEVEL`:
`config-tab is no standard table` (a cell binding needs a `STANDARD TABLE`) and
`the row of the bound table is not a structure` (a `string_table` has no
columns to bind).

### `BINDING_ERROR - the data reference passed to _bind( ) is initial ...`

Create the data, or point the reference at an attribute, before the view is
built.

### `NO DATA REFERENCES FOR BINDING ALLOWED: DEREFERENCE YOUR DATA FIRST ...`

`_bind( )` got an object reference, or a reference to a reference. Bind a
public attribute of the object, `mo_data->mv_value`, or the data itself,
`lr_data->*`.

### `APP_SERIALIZATION_ERROR - the app state could not be serialized. Please check if all generic data references are public attributes of your class`

Between two events the app instance is serialized, and one attribute cannot
be: typically a generic data reference (`REF TO data`) that is not public. The
chained previous exception names the attribute that gave up. Make the reference
public. A reference to an object whose class lacks `if_serializable_object` is
not the cause: it raises nothing and comes back initial - see
[State Lost Between Events](#state-lost-between-events) above and
[Statefulness](/cookbook/expert_more/statefulness) for resources that must
live across events.

### `APP_SERIALIZATION_ERROR - the data reference '...' is READ-ONLY: ...`

A `REF TO data` attribute is declared `READ-ONLY`. The framework has to clear
it to write the app draft and cannot. Remove `READ-ONLY`.

### `NAV_APP_TARGET_NOT_BOUND - the app passed to nav_app_call/nav_app_leave is not bound`

The variable handed to `nav_app_call( )` or `nav_app_leave( )` holds no
instance. Create it first, `NEW zcl_my_app( )`.

### `Dispatch limit of 1000 app navigations in one request reached - check for an endless nav_app_call/nav_app_leave loop in main( )`

Two apps hand control to each other forever inside a single request. The
usual cause is a `nav_app_call( )` that runs unconditionally in `main( )`
instead of inside an event branch. The sub-app's
first roundtrip then immediately navigates again. Guard the navigation; see
[Navigation](/cookbook/event_navigation/navigation/inner_app).

### `failed to load 'sap/m/....js'` — browser console, view does not appear

The error dialog shows the same message. UI5 resolved a tag in your view as a
*control class* and requested a file that does not exist. There are two causes. The first is a control name that is
not on the UI5 release your system serves. The second is a generic child tag
(``ele( `footer` )``) that names an aggregation the parent does not have **on
that release**; UI5 then tries to load it as a control. For example, the
`footer` of `sap.m.Dialog` is public only in newer releases; on an older one,
use `buttons`. The [linter](/advanced/linter) decides both against the release you
target, without a system.

### `openui5 SDK is loaded, module: ... is not available in openui5`

The same failure on a page that loads OpenUI5, for example from
`sdk.openui5.org`. Either the control is part of SAPUI5 only (`sap.ui.comp`,
`sap.viz`, …): switch the [bootstrap](/configuration/setup/ui5_bootstrapping)
to SAPUI5. Or its name is misspelled or newer than the release you load. The
[linter](/advanced/linter) tells the two apart.

### `the custom controls this view uses could not be loaded: ...`

The view uses a `z2ui5:` control, and the script with these controls did not
arrive, or not within 60 seconds. Open the URL from the message in the browser
to see what answers there.

### `Binding "/PATH" was not found in model` — browser console warning, control renders empty

Not an error — the control stays empty. UI5 usually does not
even log it. See [Binding-Path Mismatch](#binding-path-mismatch).

### `"" is of type string, expected <enum type> for property "..."` — browser console, app dies when a table empties

An enum-typed property (`type`, `state`, `valueState`, …) inside an
aggregation template is bound to a field that arrives as an empty string.
ABAP has no null, so an unfilled `TYPE string` serializes as `""`, and `""`
is a member of no UI5 enum. The first render passes; the failure comes when
the bound table is *emptied*, because UI5 then evaluates the template with no
row behind it. Keep initial values out of the model with `_bind( )`'s
`omit_initial_paths` (see the [Client API](/resources/api)), or give the
binding an explicit fallback to the enum's default value.

### `EvalError: Evaluating a string as JavaScript violates the following Content Security Policy directive ...` — a popup does not open

An old UI5 release (`1.71` to `1.82`) meets a popup that names a module it has
not loaded yet, in a binding type or a `core:require`. It evaluates the module
as a string, which the default policy forbids. Either bootstrap `1.84` or newer, or
switch `'unsafe-eval'` on for `script-src` in the user exit — see
[Security → Older releases](/configuration/security#older-releases-switching-unsafe-eval-on).

### `The server answered with an HTML page instead of the app's data ...`

Something else answered the roundtrip: usually the logon page after the SAP
session ended, or the page of a proxy. Restart the app and log on again.

### `Network error: ...`

The browser got no readable answer: the backend or the network is down, an
expired logon redirects to another host (SSO), or a CORS rule refuses the call.
**Retry** sends the same step again. With hidden error details the text is *No
connection to the server. Check the network and retry.*

### `No backend response within 600 seconds - request aborted. ...`

The roundtrip ran longer than the ten minutes the frontend waits. `main( )` may
have finished all the same, so there is no **Retry**: restart the app and check
the result before you repeat the step. A 504 from a proxy, whose timeout is
usually shorter, ends the same way. Move work of that length into a background
job.

### `Invalid response: missing S_FRONT ...`

JSON came back, but not from abap2UI5: another service answers on this URL. The
handler class of the node, or the target of the proxy route, has to call
`z2ui5_cl_ui5_http_handler`.

### `Protocol mismatch: this frontend speaks ..., the backend answered ...`

Frontend and backend come from different releases, for example when the
frontend is deployed separately. Update the older one.

### `CSRF validation failed - cross-origin request rejected`

Status 403: the `Origin` of the request names another host than the one the
handler sees, for example behind a proxy. See
[Security](/configuration/security#cross-site-request-forgery-csrf).

### `403 ICFEUCONFORBIDDEN` — separately deployed frontend, every action fails

The deployed UI5 app posts to the HTTP service path written in its
`manifest.json`, and that service does not exist under this ID on your
system. The error does not say which URL it tried. Align the
`sap.app.dataSources.http.uri` entry with the service you created — see
[S/4 Public Cloud](/configuration/s4_public_cloud) for the path the app of
the branch `cloud` ships with.

### `Literals across more than one line are not allowed` — abapGit pull, and the app class is empty afterwards

This failure happens at import time, not at runtime: a source line is longer
than 255 characters. abapGit reports the error for that object and **carries
on**. What stays behind is an empty class stub: the tree looks imported, but
the app is gone. Split the line (in your own code: break long literals into
`&&` chunks) and pull again. Check the abapGit log, not the package tree, to
see which objects really arrived.

### An icon is simply missing — no message anywhere

An unknown `sap-icon://` name is not an error: the icon pool finds nothing
and the control renders without an icon, silently. Either the name does not
exist at all (names are matched lower-cased, so a camelCase name matches
nothing), or it entered the icon
font *after* the UI5 release your system serves. The
[linter](/advanced/linter) checks every icon name against the release you
target.

### A frontend action does nothing — the reason is in the browser console

An action the browser refuses raises no error and opens no dialog. It is logged
with its name in front, for example `SCROLL_TO: no control '<id>'` or
`BINDING_CALL: method '...' not allowed`. The **Log** tab of the
[Developer Tools](/configuration/debugging) shows the same lines. Only a URL on
another origin also opens a message box.

---

For EML-specific failure handling (`FAILED` / `REPORTED`, transactional behavior, `cx_abap_behv`, `cx_abap_lock_failure`, defensive `TRY/CATCH` patterns), see the [EML](/cookbook/eml_cds_sql/eml) page.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basics V — The Developer Tools (Ctrl+F12) | [`Z2UI5_CL_SMP_APP_496`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_496.clas.abap) |

<!-- samples:end -->
