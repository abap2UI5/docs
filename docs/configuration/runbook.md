---
outline: [2, 4]
description: The Basis view of an abap2UI5 installation - the ICF node, ICM and compression, the draft table and its cleanup, the monitor tables, where to look when something breaks, static checks, SSO, and a housekeeping checklist.
---
# Basis Runbook

What the person who runs the system needs to know about an abap2UI5
installation, object by object: where to look when something breaks, and what to
do regularly. What to set once before go-live is on the
[Go-Live Checklist](/configuration/productive_usage).

The framework sets no profile parameter and knows nothing about your ICM, so the
SAP side is yours to look up. *Roundtrip* and *app draft* are explained in the
[Glossary](/get_started/glossary).

## The ICF Node

One node, one handler class, one framework call:

| | |
|---|---|
| Path | `/sap/bc/z2ui5`, the node the framework brings, or one you created in `SICF` - [Quickstart](/get_started/quickstart#_2-activate-the-http-service) |
| Handler | `z2ui5_cl_ui5_icf_handler` on the framework's node, or your class implementing `if_http_extension`, whose `handle_request` calls `z2ui5_cl_ui5_http_handler=>run( server )`; on ABAP Cloud `if_http_service_extension` and `run( req = request res = response )` |
| Verbs | `GET` answers the page - a minimal UI5 app around the embed control, checked against its `ETag` and answered with `304` when unchanged - and, with `?z2ui5-bundle`, the frontend bundle the page loads (asked for by its version and cached by the browser); `POST` is a roundtrip; `HEAD` is sent by the frontend only - the session-terminate ping and the CSRF token fetch |
| Logon | the node's logon procedure is standard ICF: whatever the *Logon Data* tab says applies, SSO included. A request that reaches the handler has passed SAP logon, and `sy-uname` is the user |
| Authorization | the node's authorization field is checked against `S_ICF`; a check of your own goes into the handler before the framework call - [Authorization](/configuration/authorization) |
| Error pages | `/sap/public/bc/icf/logoff`, where the logout event sends the browser, is the system's; its target is configured under *Error Pages → Logoff Page* of that node - [Logout](/configuration/logout#sicf-configuration) |

A node that is not active answers the ICF error page or a plain 404 before any
abap2UI5 code runs. A node that is active but whose handler class is inactive or
missing answers a 500 from ICF, not the framework's error page.

## ICM, HTTP

- **Compression.** Since 1.143.0 the handler asks the ICF runtime to gzip
  every response the client accepts compressed: the page, the frontend bundle
  (about 190 KB, under 60 KB compressed) and the roundtrip JSON. Where the ICM
  profile compresses already, this changes nothing; where it does not, it cuts
  the transfer by 70 to 85 percent. On ABAP Cloud the platform router
  compresses.
- **Caching.** The page is `ETag`-validated and may be stored, and a frontend
  bundle asked for by its version is kept by the browser; every other response
  is `no-store`. An exit entry named `cache-control` overrides the verb's
  default - [Security](/configuration/security#response-headers).
- **Request size and timeouts.** The framework sets neither. A roundtrip is one
  POST whose body carries the event and the model delta, uploaded file contents
  included. The ICM limits on request size and on the time a request may run are
  profile parameters of your system. Check them with Basis when an upload or a
  long `main( )` fails with an ICM error and not an abap2UI5 one.
- **Behind a proxy.** The CSRF check compares `Origin` against the first
  `X-Forwarded-Host` when a proxy sent one; without a proxy, switch
  `check_trust_forwarded_host` off in the exit. TLS termination in front of
  the node is invisible to the handler, which is why `Strict-Transport-Security`
  and `Cross-Origin-Opener-Policy` are not sent by default -
  [Security](/configuration/security#two-headers-only-an-https-installation-gets).

## The Draft Table `Z2UI5_T_01`

The one table of the framework: the serialized app state between two
roundtrips. Transparent, delivery class A, client-dependent, not buffered,
and deliberately without a secondary index.

| Field | Content |
|---|---|
| `MANDT`, `ID` | the client and the draft id, a 32-character UUID; the id is what the browser holds between two clicks |
| `ID_PREV`, `ID_PREV_APP`, `ID_PREV_APP_STACK` | the previous draft of the same app, the draft of the calling app, and the app stack - what Back and `nav_app_leave( )` follow |
| `UNAME` | the user who wrote the row; every read is checked against it and refused when the user differs, so a leaked or guessed id loads nothing for anyone else |
| `TIMESTAMPL` | when the row was written, UTC |
| `DATA` | the app instance as XML - every attribute of the class, whatever its visibility, bound or not |

**One `INSERT` per roundtrip, and one `DELETE` behind it.** Every roundtrip of a
stateless app writes a new row with a fresh id; only a timer tick that changed
nothing writes none. From 1.151.0 on the same save prunes the app's chain to
`draft_keep_per_chain` rows, 2 by default; the rules are on
[Sizing](/configuration/sizing#draft-table-growth). A stateful app writes a row
only where the URL carries the draft (routing, app state) and on every
navigation to another app -
[Statefulness](/cookbook/expert_more/statefulness).

**To change how long a draft is kept**, set `draft_exp_time_in_hours` in
`set_config_http_post` of the user exit. The default is **4 hours**; a value
of zero or below falls back to the default, and a value above 87,600 (ten
years) is cut to that:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_post.

    cs_config-draft_exp_time_in_hours = 1.

ENDMETHOD.
```

**Cleanup runs on every app start**, not on every roundtrip. The first request
of an app is a start from the page, a launchpad tile, a bookmark or a route
restore. It runs one `DELETE` of every row older than the expiry, across the
whole table and for every user, followed by a `COMMIT WORK`.

A shorter expiry also shortens how long a bookmark, an app-state link and a Back
step keep working. A bookmark or app-state link whose draft expired starts the
app fresh, with a toast saying so. An ordinary click on an expired draft is
answered with a `410` and the dialog *Session expired - restart the app*; the
restart is a fresh app.

**What to watch.** The table's row count: on a system where every start cleans
up, it settles at roughly two rows per app session of the last expiry window.
[Sizing](/configuration/sizing#draft-table-growth) has the estimate and the
causes of a count above it. The framework's start page shows your own count and
the total count. The Admin Cockpit's *Drafts & Housekeeping* tab shows rows,
age, owners and expiry, and deletes the expired rows on demand. It also ships
that deletion as a class for a background job
([Monitoring](/configuration/monitoring#housekeeping-as-a-job)). Without the
cockpit, a job of your own does the same:

```abap
DATA lv_cutoff TYPE timestampl.

GET TIME STAMP FIELD lv_cutoff.
" the hours of draft_exp_time_in_hours
lv_cutoff = cl_abap_tstmp=>subtractsecs( tstmp = lv_cutoff
                                         secs  = 4 * 3600 ).
DELETE FROM z2ui5_t_01 WHERE timestampl < @lv_cutoff.
COMMIT WORK.
```

Do not add a secondary index on `TIMESTAMPL` or `UNAME`: the table takes one
`INSERT` per click, an index would cost time on every write, and the delete it
would speed up runs only once per app start.

## The Monitor Tables

The framework itself persists nothing but drafts. What gets logged about
roundtrips is decided by the monitor: a class of yours implementing
`z2ui5_if_ui5_monitor`, or the Admin Cockpit. The cockpit keeps its own tables
`Z2UI5_T_20` to `Z2UI5_T_28` and `Z2UI5_T_34` to `Z2UI5_T_38` and purges them
itself by a retention setting. They hold aggregates per day, hour, app and
event, a raw row for errors and slow roundtrips, the recorded bodies, users,
settings, administrators, an audit log and alerts. A cockpit installed before
2026-11 also left tables `Z2UI5_T_CK_*` behind; its README has the copy step.
The monitor runs only when the exit sets `check_monitor_active`. A syntax error
in a monitor class is a short dump on every request, so switch it on after the
package is active and checked. Details and the field list:
[Monitoring](/configuration/monitoring).

## When Something Breaks

| Symptom | Where to look |
|---|---|
| ICF error page or a bare 404 | `SICF`: is the node active, is the handler class in its handler list and active |
| The framework's error overlay in the browser | the 500 body: the exception chain, one block per exception with class, text, source position and kernel error id, plus the app, event and draft id. The user sees the messages, *Details* and *Copy* hold the rest. With `check_hide_error_details` on, the body is `Internal Server Error` and the chain is gone - read it from the monitor's `error_text` instead, or switch the details on for one user in the exit |
| A short dump | `ST22`. The framework catches what `main( )` raises and turns it into the 500; what reaches `ST22` is what no `CATCH` stops - a syntax error in an app, an exit or a monitor class, or a kernel error |
| The system log | `SM21`, for ICF and work process messages around the time of the error |
| The request itself | the ICF recorder of `SICF` for the raw request and response on the server; the frontend's developer tools (`Ctrl+F12`) show the same from the browser's side, roundtrip by roundtrip, with an export for a bug report, but not where `check_hide_error_details` is on - [Debugging](/configuration/debugging) |
| A 410 with the dialog *Session expired - restart the app* (`NO_DRAFT_ENTRY_OF_PREVIOUS_REQUEST_FOUND` in the body) | the draft the browser named does not exist for this user: it expired, another user wrote it, or the app was stateful and its ICF session timed out (a stateful app writes no draft per roundtrip). The user restarts the app. When it happens often, the expiry or the session timeout is shorter than the breaks users take |
| A 403 `CSRF validation failed` | the `Origin` of the POST does not match the host the handler sees - a proxy that does not set `X-Forwarded-Host`, or a page that frames the app from another origin - [Security](/configuration/security#cross-site-request-forgery-csrf) |
| *The server answered with an HTML page instead of the app's data* | a logon or proxy page came back instead of the roundtrip JSON: the SAP logon session ended, or a proxy answers on the path |
| *Invalid response: missing S_FRONT* | another service answers on the URL: check the handler list of the node and the proxy route |
| *Protocol mismatch* | frontend and backend come from different releases: update the older one |
| *No backend response within 600 seconds*, or a 504 | the roundtrip ran longer than the frontend or a proxy waits. It may still have committed: check the result before the user repeats the step |

When switched on, the monitor records every failed roundtrip with its exception
chain and class: the record that outlives the browser tab.

Where SAP GUI is not at hand, the
[basis tools add-on](https://github.com/abap2UI5-addons/app-basis-tools) has three of these lists as apps in the
browser: the short dumps of a date range and user (the list of ST22 - the long
text of a dump stays there), the tRFC and qRFC monitor (SM58, SMQ1, SMQ2) and
the IDocs with their status records (WE02). All three are read-only, and its
README states them for Standard ABAP only.

## Static Checks

The framework's own CI lints the package with abaplint under three rule sets:
Standard ABAP, ABAP Cloud (released APIs only, no classic statements) and 7.02,
over `src/00` to `src/03`. Only the two mirrored libraries in `src/00/01` and
`src/00/02` are exempt from findings ([abaplint](/technical/tools/abaplint)).

An ATC or Code Inspector run of your own over the package reports findings the
project's rules do not share: mostly naming conventions, and the dynamic calls
a framework needs. They need no action. For a real defect, open an issue in the
framework's repository and name the object.

The objects are in the `Z2UI5_` namespace, which is a customer namespace by
SAP's rules and reserved for abap2UI5 by the project's. A system whose ATC
variant requires another prefix, or that needs two installations side by
side, installs the renamed build - [Namespaces, Renaming](/advanced/renaming).
Never add an object of yours under `Z2UI5_`: the next pull may ship one of
that name.

## SSO, SAML, Kerberos

Authentication belongs to the node, not to the framework: abap2UI5 adds no user
store, no token and no session concept beyond the ICF session. The node's logon
procedure may accept a logon ticket, a SAML assertion, SPNEGO, X.509 or basic
authentication. In every case the handler sees the result as `sy-uname`.
Configure it on the node like on any other ICF service. A user of an abap2UI5
app may hold up to three sessions at once: the launchpad shell, the ICF session
and a BSP context. Ending one does not end the others.
[Logout](/configuration/logout) lists which startup context owns which session,
and what the logout event ends.

## Housekeeping Checklist

The settings for go-live are on the
[Go-Live Checklist](/configuration/productive_usage). To look at regularly
afterwards:

- [ ] `draft_exp_time_in_hours` fits the longest session a user keeps open
- [ ] The row count of `Z2UI5_T_01` is watched, and a background job deletes
      expired rows on a system where app starts are rare
- [ ] The monitor is switched on only where its package is active and has
      no syntax error
- [ ] The release and the UI5 version are recorded, and the changelog is read
      before the next pull - [Versioning, Upgrade](/configuration/versioning)
- [ ] The cockpit's security traffic light is green, or every yellow has a
      reason - [Monitoring](/configuration/monitoring#admin-cockpit)
