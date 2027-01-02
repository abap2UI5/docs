---
outline: [2, 4]
description: abap2UI5 apps run stateless by default, one fresh ABAP session per roundtrip. Stateful sessions exist for the few cases that need them, with their trade-offs.
samples:
  - z2ui5_cl_smps_app_486
  - z2ui5_cl_smps_app_485
  - z2ui5_cl_smps_app_490
---
# Statefulness

By default, abap2UI5 runs **stateless** like any other UI5 freestyle app, with only REST calls to the ABAP backend. Each roundtrip starts a fresh ABAP session, runs the app class, serializes the app state into a server-side draft (table `Z2UI5_T_01`) whose id is all the browser keeps, and releases the work process. No session survives between two clicks.

For the few cases that need a sticky backend session — GUI-style locking, heavy session-bound resources, RFC connections that must stay open — abap2UI5 can run in **stateful** mode.

![Stateless: three roundtrips with nothing but an app draft between them. Stateful: the same three roundtrips inside one session that stays with the user](/cookbook/expert_more/stateless-stateful.svg)

## Stateless (default)
| Phase | What happens |
|---|---|
| **Request** | Browser sends the id of the app draft and the model delta — not the app state, which never leaves the server |
| **Process** | A free work process picks it up, reads the app instance back from its app draft, runs the app class |
| **Response** | View, model and a NEW id are returned; the app state is written to a new app draft under that id and the work process is released |

No session is kept, no enqueue is held, no `SET/GET` parameters survive. This is the recommended mode for productive apps.

App drafts do not pile up. On every save the framework deletes the older drafts of the same app and keeps the newest two, the user exit field `draft_keep_per_chain` ([User Exits](/advanced/extensibility/user_exits)); the drafts that Back, a popup, an [app state](/cookbook/event_navigation/navigation/app_state) link or a route restore still need are never deleted this way. A [timer](/cookbook/browser_interaction/timer) tick that changes nothing writes no draft.

## Stateful Sessions
On private cloud and on-premise systems, a running app can switch to stateful mode. Every following roundtrip of *this* user then lands in the same ABAP session, and ABAP globals, locks, and open RFC connections survive between events:

```abap
IF client->check_on_navigated( ).
  client->set_session_stateful( ).
ENDIF.
```

In ABAP Cloud the call compiles and does nothing: the app stays stateless.

Release it explicitly on exit:

```abap
client->set_session_stateful( abap_false ).
```

## When to Use It
Stateful sessions are useful when:

- You need an **SAP-GUI-style enqueue** that survives between user interactions — see [Locks → Stateful Session](/cookbook/expert_more/lock#_5-stateful-session).
- You hold a **resource that is expensive to set up** on every roundtrip (e.g. an open RFC destination, a long-running selection, a cached internal table that cannot be re-derived cheaply).
- You migrate a dynpro flow one-to-one and want the same session semantics during the transition.

For everything else — especially anything user-facing on a busy system — stay stateless and use [optimistic checks](/cookbook/expert_more/lock#_3-optimistic-check) or [soft locks](/cookbook/expert_more/lock#_6-soft-lock).

## Trade-offs
::: warning
A stateful session **keeps one ABAP session open per active user** for the lifetime of the app: its memory, its locks and its place on one application server, also while the user does nothing. The work process is free between two roundtrips. Use it sparingly, on internal low-traffic apps. Pair every `set_session_stateful( )` with a `set_session_stateful( abap_false )` on every exit path: otherwise a leaked enqueue blocks other users until the session times out.
:::

Rules:

- **Release on exit.** Call `set_session_stateful( abap_false )` in the back, cancel and save handlers, not only on the happy path.
- **A timeout loses the state.** A stateful app writes no app draft per roundtrip. When its session has timed out, the next click answers *Session expired*, and everything since the last app draft is gone.
- **One state per roundtrip.** Two calls in one roundtrip cancel out: the state at the end of the roundtrip is what the server gets.
- **One session for the app stack.** The session is the user's, not one app's: an app reached with `nav_app_call( )` runs in it as well, until one of them switches it off.
- **Navigation commits.** The framework still writes the app draft of a stateful app on every `nav_app_call( )` and `nav_app_leave( )`, on a roundtrip that calls `app_state_get_href( )`, and whenever the URL carries the app ([hash routing](/cookbook/event_navigation/navigation/hash), [app state](/cookbook/event_navigation/navigation/app_state)). That write is a `COMMIT WORK`, so a logical unit of work the app keeps open across roundtrips does not survive those paths.
- **Keep sessions short.** A stateful session is a held resource.
- **Public cloud is stateless only.** S/4 Public Cloud and the BTP ABAP Environment do not support stateful sessions. The released HTTP server interface of ABAP for Cloud has no `set_session_stateful`, so the framework's HTTP wrapper does nothing there: `set_session_stateful( )` compiles and runs, and the next roundtrip still lands in a fresh session. Design stateless if the app must run in the cloud.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Stateful Sessions — Basics — counts up while the session is stateful, starts over once it is not | [`Z2UI5_CL_SMPS_APP_486`](https://github.com/abap2UI5/samples-stack/blob/main/src/06/z2ui5_cl_smps_app_486.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `06-stateful-locks` |
| Stateful Sessions — Locks — ENQUEUE_E_TABLE and ENQUEUE_READ, end and restart the session | [`Z2UI5_CL_SMPS_APP_485`](https://github.com/abap2UI5/samples-stack/blob/main/src/06/z2ui5_cl_smps_app_485.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `06-stateful-locks` |
| Stateful Sessions — Navigation and Locks — every Next Lock View takes the next VARKEY, going back releases it | [`Z2UI5_CL_SMPS_APP_490`](https://github.com/abap2UI5/samples-stack/blob/main/src/06/z2ui5_cl_smps_app_490.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `06-stateful-locks` |

<!-- samples:end -->
