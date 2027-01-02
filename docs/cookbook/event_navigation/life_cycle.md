---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_495
  - z2ui5_cl_smp_app_004
description: The abap2UI5 app life cycle - every request enters main( ), and check_on_init, check_on_navigated and check_on_event tell you which case it is, pitfalls included.
---
# App Structure: init, navigated, event

Every request enters the `main` method of your app. One `IF` / `ELSEIF` chain in it tells the first start (`` client->check_on_init( ) ``), a navigation return (`` client->check_on_navigated( ) ``) and a user event (`` client->check_on_event( `EVENT_NAME` ) ``) apart.

![One roundtrip in five steps: the app draft is loaded, the user's changes are applied, main( ) runs, the response is built and the app draft is saved under a new id](/get_started/roundtrip.svg)

Your code is step 3 of the roundtrip: `main` runs on an instance the framework has just restored.

```abap
CLASS zcl_sample_life_cycle DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    " State — public so binding works (see Lifecycle Pitfalls below)
    DATA value TYPE string.

  PROTECTED SECTION.
    DATA client TYPE REF TO z2ui5_if_client.

    METHODS view_display.
    METHODS on_post.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_life_cycle IMPLEMENTATION.

  METHOD z2ui5_if_app~main.

    me->client = client.

    IF client->check_on_init( ).
      value = `World`.        " one-time setup ...
      view_display( ).        " ... and the first screen
    ELSEIF client->check_on_navigated( ).
      view_display( ).        " back from a sub-app or a value help: hand a view back
    ELSEIF client->check_on_event( `POST` ).
      on_post( ).
    ENDIF.

  ENDMETHOD.

  METHOD view_display.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

            )->ele( `Page`
                )->a( n = `title` v = `Life Cycle`

                )->tag( `Input`
                    )->a( n = `value` v = client->_bind( value )
                )->tag( `Button`
                    )->a( n = `text`  v = `Post`
                    )->a( n = `press` v = client->_event( `POST` ) ).

    client->view_display( view->stringify( ) ).

  ENDMETHOD.

  METHOD on_post.

    client->message_toast_display( |POST received: { value }| ).

  ENDMETHOD.

ENDCLASS.
```

![Which lifecycle check is true when: the first start sets init and navigated, an event sets only the event check, a return from a sub-app or a popup and a restored bookmark set navigated](/cookbook/event_navigation/which-branch.svg)

An app with no one-time setup leaves the init branch out and starts with `check_on_navigated( )`. Four rules:

1. **Store `client` on `me->client`** so handler methods can use it.
2. **Dispatch by event name** with `` check_on_event( `POST` ) ``, one `ELSEIF` per event, so that one branch runs per roundtrip. A second `IF` block, or a `CASE client->get_event( )` after the chain, can run two. An app with many events moves them into one handler method with a `CASE` inside, as the walkthrough's [Step 10](/tutorials/step-10) does.
3. **One display method per view** — `view_display( )` above, called from every branch that rebuilds the screen. `check_on_init` and `check_on_navigated` must call it. Event handlers that only change state (a button press inside a popup, a toast) skip it — see [The View Is Only Sent When You Call `view_display`](#the-view-is-only-sent-when-you-call-view-display).
4. **`check_on_init` first, `check_on_navigated` after it.** On the first call of an app instance both are true. A navigated branch that stands first takes that roundtrip, and the one-time setup in the init branch never runs.

A tiny app with one or two events writes the view and the handlers inline in the branches, as [Hello World](/get_started/hello_world) does.

## Lifecycle Pitfalls

The compiler enforces none of these rules, and all but the first go unreported at runtime.

### Bound Attributes Must Be Public
Anything passed to `client->_bind( )` must live in `PUBLIC SECTION`. Otherwise the roundtrip fails with `BINDING_ERROR - No class attribute for binding found`. Attributes that are never bound can stay protected or private. Details: [Binding → Bound Attributes Must Be Public](/cookbook/model/binding).

### The View Is Only Sent When You Call `view_display`
Without a `client->view_display( ... )` call, the browser keeps the view it has and receives only the changed values of bound attributes. This is the common case: most event handlers change state and return.

After an event, call `view_display( )` again only when the **structure** of the view changes: different controls, different bindings, a different screen. Re-sending the view on every event can cause flicker, lost scroll position, and lost focus.

### Returning From a Sub-App Hits `check_on_navigated`, Not `check_on_init`
`check_on_init( )` is true **once** — on the first call of an app instance. It does *not* fire again when an app called with `nav_app_call( )` (a popup app or a fullscreen sub-app) leaves with `nav_app_leave( )`; `check_on_navigated( )` signals that return. An app that builds its view only under `check_on_init` breaks:

```abap
" WRONG — screen is blank after returning from the sub-app
IF client->check_on_init( ).
  view_display( ).                " runs only the first time
ELSEIF client->check_on_event( `OPEN_POPUP` ).
  client->nav_app_call( ... ).
ENDIF.
```

When the sub-app is left, `main` runs again, but no branch matches. Nothing reports it: the response carries no view, and the browser keeps showing a stale or empty screen.

Display from the navigated branch as well. `check_on_navigated( )` is true:

- on the first start, together with `check_on_init( )`
- when an app it called returns with `nav_app_leave( )`, a popup app or a value help included
- when an [app draft](/get_started/glossary) is restored, from a bookmark or with the browser's Back button

An app with no one-time setup needs only this branch:

```abap
" CORRECT — the view is rebuilt on first display and on every return
IF client->check_on_navigated( ).
  view_display( ).
ELSEIF client->check_on_event( `OPEN_POPUP` ).
  client->nav_app_call( ... ).
ENDIF.
```

`check_on_nav_back( )` is true in the second case only - see [Navigating Between Apps](/cookbook/event_navigation/navigation/inner_app).

Reserve `check_on_init` for one-time setup that must *not* repeat on return, such as loading initial data or setting defaults. Anything needed to **show the screen** belongs in the navigated branch too.

### `check_on_event` Fires Once Per Roundtrip
Every request carries at most one event, and only one roundtrip is in flight at a time. What happens to an event fired while one is running:

- A click is dropped, and the busy indicator comes up.
- A click during a [timer](/cookbook/browser_interaction/timer) tick is kept and sent after the tick's response (from 1.151.0 on).
- An event registered with [`s_ctrl-check_queue_last`](/cookbook/event_navigation/backend#the-per-wire-options-s-ctrl) keeps its last occurrence and sends it as its own request after the response.

Consequences:
- **Commit your own database changes.** When `main` returns, the framework rolls back whatever the app has not committed. A handler that saves calls `COMMIT WORK` (or `COMMIT ENTITIES`) itself. Only a [stateful](/cookbook/expert_more/statefulness) app keeps its transaction open.
- **Do not assume event ordering inside one `main`.** The previous event ran in a separate request.
- **State across events lives in class attributes.** Between two events abap2UI5 serializes the whole app instance and stores it **on the server**: the app draft, a row in `z2ui5_t_01` that expires after four hours by default. Older drafts of the same app go earlier: each save keeps the newest two (`draft_keep_per_chain` in the [User Exits](/advanced/extensibility/user_exits)). The browser carries only the id of the app draft.

  Every attribute survives, whatever its visibility; unbound working state belongs in `PROTECTED`. Local variables, open cursors, acquired locks, and references to classes that are not serializable do not survive. For resources that must stay open on the server, see [Statefulness](/cookbook/expert_more/statefulness).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basics III — Lifecycle: Init, Event, Navigated | [`Z2UI5_CL_SMP_APP_495`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_495.clas.abap) |
| Basics IV — Events, Views and Roundtrips | [`Z2UI5_CL_SMP_APP_004`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_004.clas.abap) |

<!-- samples:end -->
