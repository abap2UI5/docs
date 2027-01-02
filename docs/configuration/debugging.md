---
outline: [2, 4]
description: Debugging an abap2UI5 app - the external breakpoint for an HTTP request, what the 500 body carries, and the error id that links a user's report to the monitor. Also the built-in developer tools, the ICM and ICF traces, and the debugger of the playground.
---
# Debugging
All logic runs in ABAP, so you debug it in ADT or SAP GUI: set an [external breakpoint](#external-breakpoint), because the app is called via HTTP. For the view, the model and the roundtrips, press `Ctrl+F12` in the app: the [developer tools](#developer-tools) open.

## Backend

### External breakpoint
A session breakpoint stops only the SAP GUI session it was set in. An abap2UI5 roundtrip runs in a work process of the ICF, under the user who sent the request, so set an **external** breakpoint for that user:

- **ADT**: *Run → Toggle Breakpoint* on a line of your app class, with the breakpoint type *External* (the default in ADT). When the request runs under another user, a technical user behind a destination for instance, set that user first in *Window → Preferences → ABAP Development → Debug*.
- **SAP GUI**: in SE24 / SE80, *Breakpoints → External Breakpoint*. The user it is for is set in *Utilities → Settings → ABAP Editor → Debugging*. `SRDEBUG` activates external debugging for a user without a breakpoint in the code.

Put the breakpoint in `z2ui5_if_app~main` of your class, or on the event branch you are after, and fire the event in the browser. The debugger opens on the next roundtrip that reaches the line.

### The 500 and what it carries
An exception that leaves `main( )` ends the roundtrip with HTTP 500. The browser shows the body in the error overlay; the server keeps it only when a [monitor](/configuration/monitoring) is on. The body holds:

- the **full exception chain**: every previous exception with its class, source position and attributes
- the app, the event and the draft id
- an **error id** (`id : …`)
- the system id, the release and the time, but not the host name, the client or the user

With `check_hide_error_details = abap_true` in `set_config_http_post` of the [user exit](/advanced/extensibility/user_exits), the body is only `Internal Server Error` - a setting for [production](/configuration/productive_usage). From 1.153.0 on the user then sees one plain sentence with Retry or Restart and no error id, and the developer tools stay closed.

A monitor still gets the chain, with the error id: the Admin Cockpit's Errors tab shows it for every occurrence, a monitor of your own reads `is_roundtrip-error_text`. When the details are hidden, find the roundtrip by time, app and user.

- On a development system, leave the details visible.
- On a productive system, switch the monitor on before you hide them. Otherwise the details of an error are lost with the response.

## Frontend
On the frontend, abap2UI5 is a standard UI5 app: the usual UI5 and browser tools work.

### Developer Tools
Press `Ctrl+F12` in the app to open them (not where `check_hide_error_details` is on):
![The developer tools on the Roundtrips tab, with two recorded roundtrips of the Hello World app](/configuration/debug.webp)

*The developer tools on the Roundtrips tab, with two recorded roundtrips of the Hello World app*

Six tabs cover the whole roundtrip:

- **Overview**: the app, the draft id, the last event and the UI5 version. **Open on Error** here opens the tools by themselves when an error is logged
- **Problems**: the last error and the log
- **Roundtrips**: each request and its response, with the sub-tabs **History**, **Request**, **Response**, **Actions**, **Model Diff**, **View Diff** and **Journey** (press **Record Journey** and click through the app; **Export ABAP Unit** turns the steps into a local test class for the [headless frontend](/tutorials/step-12#testing-the-roundtrip)). The two diffs stay empty until you switch on **Record Payloads** on this tab
- **View & Data**: the rendered XML and the model of the view you pick (main, popup, popover, nested)
- **System**: the environment and the ABAP source of the app
- **Search**: one term across all tabs

For a problem while the app starts, add `z2ui5-devtools=1` to the URL: the tools open with the page. A tab key instead of `1` opens that tab, for example `z2ui5-devtools=HISTORY` or `z2ui5-devtools=LOG`.

- **Export**, in the footer next to **Copy View** and **Report a Bug**, puts everything into one text for a bug report, the ABAP source of the app included.
- Values under a name that stands for a credential (`PASSWORD`, `SECRET`, `API_KEY`, …) are shown and exported as `***`. Only the name decides: a secret in `MV_TEXT` is in the export, so read it before you post it.
- **Retry**, **Restart** and **Logout** are with the error on the Problems tab, **Open in ADT** is with the ABAP source on the System tab.

### UI5 Inspector
The [UI5 Inspector](https://chromewebstore.google.com/detail/ui5-inspector/bebecogbafbighhaildooiibipcnbngo) of SAP, a Chrome extension, works with abap2UI5 apps as well.

## When the request does not reach the app
A request can fail before `main( )` runs: a 401, a 403 from the [CSRF check](/configuration/security#cross-site-request-forgery-csrf) or from the node's authorization, a 404 on the service path, a timeout. The [Basis Runbook](/configuration/runbook#when-something-breaks) lists the symptoms with their causes. Two standard traces show the request on the server:

- **`SICF` → the node → *Edit → Trace*** records every request of that node with its headers and its status. The *Error Pages* tab of the node decides what a logon or an authorization failure shows instead of your app.
- **`SMICM` → menu *Goto → Trace File*** shows the request on the ICM level: the host it came in on, the path, and whether a web dispatcher or a proxy rewrote it. Set trace level 2 or higher for one reproduction, and back to 1 afterwards. A wrong `Origin` or a wrong forwarded host shows up there. The HTTP cache behind a stale frontend is cleared there too (menu *Goto → HTTP Plug-In → Server Cache → Invalidate*).

The browser's network tab shows the request as the frontend sent it, with the status and the body of the response.

## In the playground
The [**playground**](https://abap2ui5.github.io/browser-playground/) runs your class in the browser and has a debugger of its own, without a system. Click left of a line number (or press `F9`) to set a breakpoint, or write `BREAK-POINT`. The next roundtrip that reaches the line stops there. The **Debugger** tab under the editor then shows the call stack, the locals and parameters, the attributes of `me` and the system fields. The keys are the SAP debugger's: `F5` step into, `F6` step over, `F7` return, `F8` continue, `Shift+F8` stop.

It also offers:

- run to the cursor
- a condition on a breakpoint (`lv_count > 5`)
- watches and watchpoints
- a stop at `RAISE EXCEPTION`
- a value changed by double-click
- a table opened as a grid
- the value under the mouse while stopped

It stops in your own classes only, in roundtrips, unit tests and class constructors.

## Issues
If you suspect a bug in the abap2UI5 framework, build a minimal sample that reproduces it and open an issue on the abap2UI5 repository.
