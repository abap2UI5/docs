---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_496
description: Why an abap2UI5 app fails, by symptom and by error text, and where to look. Among them an empty binding, a non-public attribute, malformed XML and a missing view_display.
---
# Common Failures

Many failures raise no ABAP exception: they surface only in the browser, or not at all. The first sections cover the ten most common ones by symptom. If you have an error text, go to the [Error Index](#error-index).

::: tip Developer Tools first
Press `Ctrl+F12` in the running app to open the built-in [Developer Tools](/configuration/debugging). **Problems** has the tabs **Error** and **Log**, **Roundtrips** the tabs **Request** and **Response**. They show most of what the steps below look for in the browser DevTools.
:::

## Binding-Path Mismatch

A path in the view does not exist in the JSON model on the frontend. Typical causes: a hand-written path is mistyped or not in upper case, or its attribute was renamed or is bound nowhere with `_bind( )`. **No** ABAP exception is raised; the control renders empty or with a default value.

Where to look:
- **Developer Tools.** Under **View & Data**, the **Bindings** view of a slot lists the attributes the view binds that the model does not have. Start here: UI5 usually logs nothing.
- **Network tab.** The response of the roundtrip that sent the view has the JSON model under `MODEL`. Look for the field and compare its name with your path. A later response has `MODEL`, or `MODEL_PATCH` with the changes, only when a bound value changed.
- **Linter.** The backend never learns that the binding failed. The [linter](/advanced/linter) reports a hand-written path without a match before the run (`unknown-binding-path`).

User input is lost as well: the ABAP attribute keeps its old value after the next event.

## Bound Attribute Not Public

`_bind( )` finds only attributes of the `PUBLIC SECTION`. For a `PROTECTED` or `PRIVATE` attribute, or a local variable, the framework raises `z2ui5_cx_ui5_util_error` with

```
BINDING_ERROR - No class attribute for binding found -
Please check if the bound values are public attributes of your class
```

The roundtrip answers 500, and the message appears in the error dialog. (A cell binding `_bind( val = … tab = … )` raises it as `BINDING_ERROR_TAB_CELL_LEVEL`, with the row and the table.)

**Fix**: move every attribute you bind to the `PUBLIC SECTION`. Attributes that are not bound can stay private.

See [App Structure → Bound Attributes Must Be Public](/cookbook/event_navigation/life_cycle#bound-attributes-must-be-public).

## Type Coercion Without an Explicit UI5 Type

ABAP and UI5 do not share a type system:

- a `d` field is sent as the ISO string `2024-01-15`, a `t` as `12:30:00` and a `timestamp` as `2024-01-15T12:30:00Z`
- packed numbers arrive as JSON numbers without locale formatting
- a flag declared as `c LENGTH 1` is sent as the string `"X"`
- only the boolean ABAP types (`abap_bool`, `abap_boolean`, `xsdboolean`, `flag`, `xfeld`) become a JSON `true` / `false`

The control renders the raw value, parses it wrong, or treats it as empty.

Where to look:
- **Symptom**: a `DatePicker` ignores the locale or shows the wrong pattern. A `CheckBox` is always unchecked although the flag is `'X'`. Numeric inputs lose decimals or show the wrong separator.
- **Fix**: type the flag `abap_bool` and bind it directly; attach a `sap.ui.model.type.Date` / `Float` / `Currency` to the binding where the locale or the pattern matters, or write a formatter.

See [Binding → Data-Type Mapping](/cookbook/model/binding#data-type-mapping) for the type-mapping table and [Formatter](/cookbook/model/formatter) for the patterns.

## Write-Back Through a Typed Formatter

In a binding with `parts: [ … ], type: 'sap.ui.model.type.…'`, the type formats the value for display and parses the input. If the input does not match the locale, pattern, decimals or currency code, UI5 drops the write-back. The ABAP attribute keeps its old value, and the next event arrives with stale data.

Where to look:
- **The field itself.** UI5 marks it as invalid and shows the type's message, for example `Enter a valid date …`.
- **The user typed something invalid.** `t_model_skipped` is empty then. Send the number of messages with the event and refuse the save, see [A Binding with a UI5 Type](/cookbook/model/binding#a-binding-with-a-ui5-type).
- **Fix**: verify that `formatOptions` and `constraints` cover both the display and the parse direction, and that every entry in `parts` uses `path = abap_true`, which gives the raw model path instead of the full `{…}` binding string.

See [Formatter](/cookbook/model/formatter).

## Malformed XML

UI5 parses the view XML on the frontend. A view it cannot build ends in the error dialog, and the message names the cause:

- **XML syntax error** in a hand-written XML string (unclosed tag, bad escape) — `XML parse Error for …`, with the reason and the line.
- **Unknown control or namespace** — `failed to load sap/m/NotAControl.js …`, or `openui5 SDK is loaded, module: … is not available in openui5`.
- **Wrong child type** — `"…" is not valid for aggregation "…" of …`. Where the aggregation accepts an interface, UI5 only logs this, and the layout comes out wrong without an error. See the warning on the [Building a View](/cookbook/view/definition) page.

ABAP notices none of these: `view_display( )` accepts any string, and the roundtrip answers 200. The view builder refuses only an invalid call, with [`VIEW_BUILDER_ERROR`](#view-builder-error). The [linter](/advanced/linter) finds such errors without a system.

## Forgotten `view_display( )` After a Structural Change

The frontend keeps the previous view until the app sends a new one. Call `client->view_display( view->stringify( ) )` in the `check_on_init( )` branch, after a navigation return, and whenever the **structure** of the view changes (different controls, another screen).

Where to look:
- **Symptom**: blank page on first load (the `check_on_init` branch is missing `view_display`), or a button without a visible effect although the handler ran.
- **ABAP debugger**: check that the `ELSEIF client->check_on_event( ... )` branch runs. If it does, look for a missing `view_display( )` call.

See [App Structure → The View Is Only Sent When You Call `view_display`](/cookbook/event_navigation/life_cycle#the-view-is-only-sent-when-you-call-view-display).

## Re-Rendering on Every Event

The opposite mistake: every event handler calls `view_display( )`, even when only data changed. The effects:
- visible flicker on each click,
- lost scroll position in tables,
- lost focus and cursor position in inputs,
- slower responses on large views.

Call it only when the view structure changes. For everything else (an edit, a save, a row update, a popup close), change the public attribute and return: the framework sends the changed bound values, and the view shows them.

See [App Structure → Lifecycle Pitfalls](/cookbook/event_navigation/life_cycle#lifecycle-pitfalls).

## Popup Not Destroyed

A popup stays open until the handler that ends it (Save, Cancel, OK) calls `client->popup_destroy( )`, and it blocks the page behind it. It also closes when the user presses Escape, when a new `view_display( )` replaces the screen, or when the app calls or leaves another app.

Where to look:
- **Symptom**: the dialog is still open after Save or Cancel although the handler ran, and the page behind it cannot be clicked.
- **Fix**: call `popup_destroy( )` in **every** branch that ends the dialog, Save and Cancel alike.

See [Popup](/cookbook/popup_popover/popup) and the worked example in [the tutorial's Popups step](/tutorials/step-7).

## Event-Name Casing Mismatch

``client->check_on_event( `POST` )`` matches only if the XML fires the event with the exact same string — case included. Typical mistakes: ``press = client->_event( `post` )`` paired with ``ELSEIF client->check_on_event( `POST` )``, or stray whitespace from a string template. No branch runs, and the click appears to do nothing.

Where to look:
- **Browser network tab**: the request contains the event name. Compare it with the literal in your `check_on_event( )`.
- **Fix**: declare a constant per event name and use it at both ends, so a typo fails to compile. `client->cs_event-*` are the frontend actions of `follow_up_action( )`, not names for your own events.

## State Lost Between Events

Between two events the app instance is stored in the [app draft](/get_started/glossary), a record on the **server**.

- **Survives**: attributes of serializable types, at any visibility.
- **Is lost**: local variables, `DATA(...)` declarations inside an event handler, open database cursors, locks, and references to objects that are not serializable.

Where to look:
- **Symptom**: a value set in one event, or calculated in `check_on_init`, is empty on the next event. A singleton or other global state is reset.
- **Fix**: keep the value in an attribute with a concrete, serializable type. Only `_bind( )` needs it to be public. An attribute that cannot be serialized can also end in `APP_SERIALIZATION_ERROR`. For file handles, locks or expensive caches across events, see [Statefulness](/cookbook/expert_more/statefulness).
- **The app draft expires.** Four hours by default. The next click in an app left open longer ends in the dialog *Session expired - restart the app*. A bookmark or an app state link starts the app fresh, with a toast saying so.

## Error Index

Error texts from the error dialog and the browser console, each with its cause
and the fix.

### `The app 'ZCL_...' does not exist in the system or does not implement z2ui5_if_app.`

The class named in `?app_start=` has a typo, is not activated, or does not
implement `z2ui5_if_app`. Fix the name, activate the class or add the
interface. The [Quickstart](/get_started/quickstart#_3-first-launch) covers
other failures of the first launch.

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

A `_bind( )` on an attribute that is not public, or on a local variable. See
[Bound Attribute Not Public](#bound-attribute-not-public).

### `BINDING_ERROR_TAB_CELL_LEVEL - Row index out of range`

A cell binding, `client->_bind( val = … tab = … tab_index = … )`, names a
row the table does not have. Either the index is off (it is 1-based, like
every ABAP index), or the table was refilled or shortened after the index was
computed and before the view was built. Rebuild the view from the current
table state. Up to 1.153.0 an empty table does not raise this error.

### `BINDING_ERROR_TAB_CELL_LEVEL - No class attribute for binding found in row <n> of '<table>' - Please check if the bound values are public attributes of your class`

The same cell binding, but `val` is not a field of the row `tab_index` names.
The usual cause is a copy, such as a work area with the same value. Bind the
component of the table row itself, `tab[ n ]-comp`.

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

### `Binding Error - Two different filters used for the same attribute (...)`

One attribute is bound twice, once with `omit_initial` and once with
`omit_initial_paths`. Use the same option in every `_bind( )` of the attribute.

### `Binding Error - _bind( json = abap_true ) needs an attribute that HOLDS JSON text ...`

`json` was set for a structure, a table or an object. Write the JSON into a
`string` attribute and bind that one; see
[Compose the JSON in ABAP](/cookbook/model/binding#compose-the-json-in-abap).

### `APP_SERIALIZATION_ERROR - the app state could not be serialized. Please check if all generic data references are public attributes of your class`

One attribute cannot be serialized, typically a generic data reference (`REF TO
data`) that is not public. The previous exception in the chain names the
attribute. Make the reference public.

A reference to an object whose class lacks `if_serializable_object` is not the
cause: it raises nothing and comes back initial. See
[State Lost Between Events](#state-lost-between-events).

### `APP_SERIALIZATION_ERROR - the data reference '...' is READ-ONLY: ...`

A `REF TO data` attribute is declared `READ-ONLY`, so the framework cannot
write the app draft. Remove `READ-ONLY`.

### `NAV_APP_TARGET_NOT_BOUND - the app passed to nav_app_call/nav_app_leave is not bound`

The variable handed to `nav_app_call( )` or `nav_app_leave( )` holds no
instance. Create it first, `NEW zcl_my_app( )`.

### `Dispatch limit of 1000 app navigations in one request reached - check for an endless nav_app_call/nav_app_leave loop in main( )`

Two apps call each other endlessly in one request. The usual cause is a
`nav_app_call( )` that runs in `main( )` without a condition. Move it into an
event branch; see [Navigation](/cookbook/event_navigation/navigation/inner_app).

### `failed to load 'sap/m/....js'` — browser console, view does not appear

The error dialog shows the same message. UI5 took a tag in your view for a
control and requested a file that does not exist. There are two causes:

- The control does not exist on the UI5 release your system serves, or its name
  is misspelled.
- The tag names an aggregation the parent does not have **on that release**. For
  example, the `footer` of `sap.m.Dialog` is public only in newer releases; on
  an older one, use `buttons`.

The [linter](/advanced/linter) checks both against the release you target.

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

The control stays empty, and UI5 usually does not even log it. See
[Binding-Path Mismatch](#binding-path-mismatch).

### `"" is of type string, expected <enum type> for property "..."` — browser console, app dies when a table empties

An enum-typed property (`type`, `state`, `valueState`, …) inside an
aggregation template is bound to a field that arrives as an empty string, which
no UI5 enum accepts. The first rendering works; the failure comes when the
bound table is *emptied*. Keep initial values out of the model with the
parameter `omit_initial_paths` of `_bind( )` (see the
[Client API](/resources/api)), or give the binding a fallback to the enum's
default value.

### `EvalError: Evaluating a string as JavaScript violates the following Content Security Policy directive ...` — a popup does not open

An old UI5 release (`1.71` to `1.82`) meets a popup that names a module it has
not loaded yet, in a binding type or a `core:require`. It evaluates the module
as a string, which the default policy forbids. Either bootstrap
`1.84` or newer, or switch `'unsafe-eval'` on for `script-src` in the user exit — see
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

### `Invalid URL. Only relative URLs to the same domain are allowed.`

`open_new_tab` got a URL of another site. `location_reload` answers
`Invalid redirect URL. …` and `system_logout` `Invalid logout URL. …` for the
same reason. For an external page use `urlhelper` with `REDIRECT`, see
[URL Handling](/cookbook/browser_interaction/url_handling#open-a-new-tab).

### `CSRF validation failed - cross-origin request rejected`

Status 403: the `Origin` of the request names another host than the one the
handler sees, for example behind a proxy. See
[Security](/configuration/security#cross-site-request-forgery-csrf).

### `403 ICFEUCONFORBIDDEN` — separately deployed frontend, every action fails

The HTTP service path in the `manifest.json` of the deployed UI5 app does not
exist on your system. Set the entry `sap.app.dataSources.http.uri` to the
service you created — see
[S/4 Public Cloud](/configuration/s4_public_cloud) for the path the app of
the branch `cloud` ships with.

### `Package 01 has a subpackage with the same name` — abapGit pull

The repository was linked with the folder logic *Full*, which turns both
`src/00/01` and `src/01/01` into a package `01`. Link it again with the folder
logic **`PREFIX`** and a short package name such as `ZABAP2UI5`. The related
message `Package … exceeds ABAP 30-characters name limit` means that the package
name is too long for the sub-packages.

### `Sending of dynpros is not possible ...`

Code called by the app opens a SAP GUI screen: `CALL SCREEN`, a `POPUP_TO_…`
function module, an ALV, a BAPI or an exit with a dialog. An HTTP request has no
SAP GUI. Call the variant without a dialog, or ask the question with a
[popup](/cookbook/popup_popover/popup) of your own before the call.

### `Literals across more than one line are not allowed` — abapGit pull, and the app class is empty afterwards

A source line is longer than 255 characters. abapGit reports the error for that
object and **carries on**, so an empty class stays behind. Split the line
(break long literals with `&&`) and pull again. The abapGit log shows which
objects really arrived; the package tree does not.

### An icon is simply missing — no message anywhere

An unknown `sap-icon://` name raises no error. Either the name does not exist
(icon names are lower case, so a camelCase name matches nothing), or it is newer
than the UI5 release your system serves. The [linter](/advanced/linter) checks
every icon name against the release you target.

### White screen — a blank page, no dialog

- UI5 did not load. The browser console (`F12`) names the file, for example a
  blocked CDN: see [Bootstrapping](/configuration/setup/ui5_bootstrapping).
- The handler sent no view: see
  [Forgotten `view_display( )`](#forgotten-view-display-after-a-structural-change).

### Nothing happens after a click — the button does nothing

- The event name in the view and in `check_on_event( )` differ: see
  [Event-Name Casing Mismatch](#event-name-casing-mismatch).
- The click was dropped because another event was still running: see
  [Enter in an Input](/cookbook/event_navigation/backend#enter-in-an-input).
- The handler ran but sent no new view: see
  [Forgotten `view_display( )`](#forgotten-view-display-after-a-structural-change).
- The browser refused a frontend action: see the next entry.

### A frontend action does nothing — the reason is in the browser console

A refused action raises no error and opens no dialog. The console shows it with
its name in front, for example `SCROLL_TO: no control '<id>'` or
`BINDING_CALL: method '...' not allowed`. The **Log** tab of the
[Developer Tools](/configuration/debugging) shows the same lines. Only a
refused URL also opens a message box.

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
