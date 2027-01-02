---
outline: [2, 4]
description: Debugging an abap2UI5 app - the external breakpoint for an HTTP request, what the 500 body carries, and the error id that links a user's report to the monitor. Also the built-in developer tools, the ICM and ICF traces, and the debugger of the playground.
---
# Debugging
All logic runs in ABAP, so you debug it in ADT or SAP GUI: set an [external breakpoint](#external-breakpoint), because the app is called via HTTP. For the view, the model and the roundtrips, press `Ctrl+F12` in the app: the [developer tools](#developer-tools) open.

## Backend

### External breakpoint
A session breakpoint stops only the SAP GUI session it was set in, and an abap2UI5 roundtrip runs in a work process the ICF picked, under the user who sent the request. So set an **external** breakpoint, for that user:

- In ADT: *Run → Toggle Breakpoint* on a line of your app class, with the breakpoint type *External* (the default in ADT). When the request runs under another user than yours, set that user first in *Window → Preferences → ABAP Development → Debug*. That is the case for a technical user behind a connector or a destination, for instance.
- In SAP GUI: in the editor, *Utilities → Settings → ABAP Editor → Debugging* holds the user the external breakpoints are for. The breakpoint button in SE24 / SE80 sets external breakpoints with *Breakpoints → External Breakpoint*. `SRDEBUG` activates external debugging for a user without a breakpoint in the code.

Then fire the event in the browser: the debugger opens on the next roundtrip that reaches the line. Put the breakpoint in `z2ui5_if_app~main` of your class, or on the event branch you are after; a breakpoint in the framework is rarely needed, since everything an app does runs inside its own `main( )`.

### The 500 and what it carries
An exception that leaves `main( )` ends the roundtrip with HTTP 500. The browser shows the body of that response in the error overlay; it is kept nowhere else unless a [monitor](/configuration/monitoring) is on. The body holds:

- the **full exception chain**: every previous exception with its class, source position and attributes
- the app, the event and the draft id
- an **error id** (`id : …`)
- the system id, the release and the time - but not the host name, the client or the user, because the body reaches the browser

With `check_hide_error_details = abap_true` in the user exit's `set_config_http_post` (see [User Exits](/advanced/extensibility/user_exits)), the body is replaced by `Internal Server Error` — the hardening for productive systems on the [Security](/configuration/security) page. From 1.153.0 on the user then sees one plain sentence with Retry or Restart and no id, and the developer tools stay closed.

The chain is still on the server when a monitor is on: the Admin Cockpit's Errors tab shows it for every occurrence, and a monitor of your own gets it in `is_roundtrip-error_text`. It carries the same error id the user sees. With hidden details the user sees no id, so find the roundtrip by time, app and user.

- On a development system, leave the details visible.
- On a productive system, switch the monitor on before you hide them. Otherwise the details of an error are lost with the response.

## Frontend
On the frontend, abap2UI5 is a standard UI5 app: the usual tools and debugging features work.

### Developer Tools
Press `Ctrl+F12` to open the built-in **Developer Tools** of abap2UI5:
![The developer tools on the Roundtrips tab, with two recorded roundtrips of the Hello World app](/configuration/debug.webp)

*The developer tools on the Roundtrips tab, with two recorded roundtrips of the Hello World app*

Six tabs cover the whole roundtrip:

- **Overview**: the app, the draft id, the last event and the UI5 version. **Open on Error** here opens the tools by themselves when an error is logged
- **Problems**: the last error and the log
- **Roundtrips**: each request and its response, with the sub-tabs **History**, **Request**, **Response**, **Actions**, **Model Diff**, **View Diff** and **Journey** (a click-through recorded as steps; **Export ABAP Unit** turns it into a local test class for the [headless frontend](/tutorials/step-12#testing-the-roundtrip)). The two diffs stay empty until you switch on **Record Payloads** on this tab
- **View & Data**: the rendered XML and the model of the view you pick (main, popup, popover, nested)
- **System**: the environment and the ABAP source of the app
- **Search**: one term across all tabs

To catch a problem that happens while the app starts, add `z2ui5-devtools=1` to the URL: the tools then open with the page.

The footer offers **Copy View**, **Report a Bug** and **Export**. Export bundles everything, including the running app's ABAP class source, into one text you can attach to a bug report. Values under a name that stands for a credential (`PASSWORD`, `SECRET`, `API_KEY`, …) are shown and exported as `***`. Only the name decides, so read an export before you post it: a secret in `MV_TEXT` is in it. **Retry**, **Restart** and **Logout** stand with the error on the Problems tab, **Open in ADT** with the ABAP source on the System tab. Error popups also carry a copy-to-clipboard button for the same purpose.

### UI5 Inspector
Another option: the SAP default debugging tool, the [UI5 Inspector](https://chromewebstore.google.com/detail/ui5-inspector/bebecogbafbighhaildooiibipcnbngo).

## When the request does not reach the app
A request that fails before `main( )` runs — a 401, a 403 from the [CSRF check](/configuration/security#cross-site-request-forgery-csrf) or from the node's authorization, a 404 on the service path, a timeout — leaves no 500 body to read. Two standard traces say what happened to it:

- **`SICF` → the node → *Edit → Trace*** records every request of that node with its headers and its status. The *Error Pages* tab of the node decides what a logon or an authorization failure shows instead of your app.
- **`SMICM` → menu *Goto → Trace File*** shows the request on the ICM level: the host it came in on, the path, and whether a web dispatcher or a proxy rewrote it. Set trace level 2 or higher for one reproduction, and back to 1 afterwards. A wrong `Origin` or a wrong forwarded host shows up there. The HTTP cache behind a stale frontend is cleared there too (menu *Goto → HTTP Plug-In → Server Cache → Invalidate*).

The browser's network tab beside them shows the request as the frontend sent it: the status, the body of the response and, for a 500, the same text the overlay shows.

## In the playground
The [**playground**](https://abap2ui5.github.io/browser-playground/) runs your class in the browser, and it has a debugger of its own. It needs no system and no external breakpoint. Click left of a line number (or press `F9`) to set a breakpoint, or write `BREAK-POINT`. The next roundtrip that reaches the line stops there. The **Debugger** tab under the editor then shows the call stack, the locals and parameters, the attributes of `me` and the system fields. The keys are the SAP debugger's: `F5` step into, `F6` step over, `F7` return, `F8` continue, `Shift+F8` stop.

It also offers:

- run to the cursor
- a condition on a breakpoint (`lv_count > 5`)
- watches and watchpoints
- a stop at `RAISE EXCEPTION`
- a value changed by double-click
- a table opened as a grid
- the value under the mouse while stopped

It stops in your own classes only; the framework runs without breakpoints. It stops in unit tests and class constructors as well as in roundtrips.

## Issues
If you suspect a bug in the abap2UI5 framework, build a minimal sample that reproduces it and open an issue on the abap2UI5 repository.
