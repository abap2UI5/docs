---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_468
  - z2ui5_cl_smp_app_480
  - z2ui5_cl_smp_app_499
description: The URL hash in abap2UI5 - the framework's app routing with its modes, an app that owns its own hash with hash_set, hash_replace and hash_back, and which of the three owners to pick.
---
# URL Hash and Routing

The URL hash decides what the browser's Back button, a reload and a bookmark
do. One owner writes it per app, and there are three candidates:

| Owner | Turned on with | The hash then reads |
|---|---|---|
| **the framework's router** | `cs_event-hash_routing` | `#/app/<CLASS>/<DRAFT>` in mode `keep`, `#/app/<CLASS>` in mode `fresh` — one route per app on the stack |
| **your app** | `cs_event-hash_attach_changed` | whatever you write with `hash_set( )` — `#/detail`, a state of your own naming |
| **the app state** | `client->app_state_set_active( )` | `#/app/<CLASS>/<DRAFT>` — the router in mode `keep`, its drafts kept until they expire; see [App State](/cookbook/event_navigation/navigation/app_state) |

They cannot be combined. With none of them, the app hash stays empty.

![The four URL modes - default, app state, hash routing, app-owned hash - and what reload, the Back button and a bookmark do in each](/cookbook/event_navigation/url-modes.svg)

::: tip The names follow UI5's
The `hash_*` names come from `sap/ui/core/routing/HashChanger`, the UI5 class
that reads and writes the part of the URL after the `#`: `hash_set( )` is
`setHash`, `hash_replace( )` is `replaceHash` and `cs_event-hash_attach_changed`
is `attachHashChanged`.
:::

## Framework routing

By default, the browser's Back button leaves the abap2UI5 page. With framework
routing, the URL hash names the running app and Back/Forward move between your
apps.

### Enabling routing

Enable routing with
`client->follow_up_action( client->cs_event-hash_routing )` — typically in
the launcher app's `check_on_init` branch:

```abap
METHOD z2ui5_if_app~main.

  IF client->check_on_init( ).
    " an empty t_arg means cs_nav_mode-keep
    client->follow_up_action( client->cs_event-hash_routing ).
    view_display( ).
  ELSEIF client->check_on_navigated( ).
    view_display( ).
  ENDIF.

ENDMETHOD.
```

**One call is enough.** The framework remembers the mode with the app, and an
app without a mode of its own takes over the mode of the app the navigation
comes from, with `nav_app_call( )` and with `nav_app_leave( )` alike. So
routing enabled in the launcher covers every app it calls, and a plain launcher
is routed once a routed app has returned to it. An app that wants no route
sets `cs_nav_mode-default` itself; that also removes the route from the URL.

### Routing modes

The mode, a constant of `cs_nav_mode`, decides what Back/Forward, a reload, or a
bookmark restores:

| Mode      | Route                     | Back / Forward / reload / bookmark restore                                                                                     |
| --------- | ------------------------- | ------------------------------------------------------------------------------------------------------------------------------ |
| `default` | *(no route)*              | No routing: Back and Forward leave the page.                                                                                   |
| `fresh`   | `#/app/<CLASS>`           | The app starts **fresh**: a clean instance, no preserved input.                                                                |
| `keep`    | `#/app/<CLASS>/<DRAFT>`   | The preserved state is restored (all user input), or the app starts fresh when its [app draft](/get_started/glossary) is gone. |

```abap
" route by class only - Back/reload/bookmark always restart the app fresh
client->follow_up_action( val   = client->cs_event-hash_routing
                          t_arg = VALUE #( ( client->cs_nav_mode-fresh ) ) ).
```

The route wins over `app_start`: a reload of
`?app_start=zcl_a#/app/ZCL_B/<DRAFT>` starts `ZCL_B`.

::: tip Back restores the calling app as the user left it
In `keep` mode, pressing Back after a `nav_app_call( )` restores the calling app
**as the user left it**, including what they typed before the event that made
the call.
:::

::: warning Draft expiry
A `keep` route needs the app draft it names. Each save deletes the app's older
drafts except the newest two (`draft_keep_per_chain`), and the rest expire after
four hours (`draft_exp_time_in_hours`); both are
[User Exits](/advanced/extensibility/user_exits) fields. So a bookmark taken in
`keep` mode starts the app fresh once the user has worked on. Use the
[App State](/cookbook/event_navigation/navigation/app_state) for links that must
last. A draft also belongs to the user who created it: for anyone else the route
starts the app fresh. An app that `nav_app_call( )` normally starts then has no
caller and none of the attributes the caller sets, so handle a missing key.
:::

::: warning A `keep` restore enters through `check_on_navigated`, not `check_on_init`
Restoring a `keep` route (browser Back/Forward, a reload, a bookmark) loads the
app from its app draft and runs `main( )` with `client->check_on_navigated( )`
true and `check_on_init( )` false. Render the view in the navigated branch (see
[App Structure](/cookbook/event_navigation/life_cycle#returning-from-a-sub-app-hits-check-on-navigated-not-check-on-init)),
in **every** app reachable through routing. Otherwise the browser keeps showing
the previous screen.
:::

### Navigating by route

There is no separate route-navigation event. With routing enabled,
`client->nav_app_call( )` also pushes a history entry for the route, so Back
returns to the calling app:

```abap
client->nav_app_call( NEW zcl_sample_new_app( ) ).
```

`nav_app_leave( )` does not step back in the browser history. It replaces the
entry of the called app with the route of the caller, so the next browser Back
shows the caller once more.

## App-owned routing

With `cs_event-hash_attach_changed` the URL follows the screens **inside** one
app (a list and a detail, a wizard, a FlexibleColumnLayout), as a UI5 router
does: no hash on start, `#/detail` while the user is on the detail page. The
browser Back button switches pages inside the *running* instance.

Register it with the name of a backend event, in `view_display( )`:

```abap
" the registration dies with an app switch, so re-assert it on every render
client->follow_up_action( val   = client->cs_event-hash_attach_changed
                          t_arg = VALUE #( ( `HASH_CHANGED` ) ) ).
```

From then on the app owns the whole hash and the framework leaves it alone:

| Call | UI5 equivalent | What it does |
|---|---|---|
| ``client->hash_set( `/detail` )`` | `HashChanger#setHash`, the router's `navTo` | writes `#/detail` as a **pushed** history entry — Back has a step to take |
| ``client->hash_replace( `/detail` )`` | `HashChanger#replaceHash`, `navTo( …, true )` | writes the same hash with **no** new entry — Back skips it |
| `cs_event-hash_back` | the `onNavBack` pattern | one real, **consumed** step back in the browser history |

A hash change the app did **not** write itself — browser Back/Forward, a manual
edit of the address bar — fires the registered event. Every request carries the
current hash in `s_config-hash`:

```abap
IF client->check_on_event( `HASH_CHANGED` ).
  " the router's routeMatched: show the page the hash now names.
  " s_config-hash is the browser's raw location hash - `#/detail`,
  " and inside a launchpad the shell's own part stands in front of it
  check_detail = xsdbool( client->get( )-s_config-hash CS `/detail` ).
ENDIF.
```

A cold start on `#/detail` (a reload, a bookmark, a shared link) fires no event.
Read `s_config-hash` in the first-display branch as well, before
`view_display( )`, so that the app starts on the detail page.

### Stepping back

`cs_event-hash_back` is the in-app back button. Its argument is a fallback hash
for a user who opened `#/detail` directly:

```abap
)->a( n = `navButtonPress` v = client->follow_up_action(
          val   = client->cs_event-hash_back
          t_arg = VALUE #( ( `/` ) ) ) )
```

Normally it is one real step back (`window.history.go(-1)`), and the resulting
hash change fires the registered event. When *this page load* has pushed no
hash, a plain Back would leave the app. The fallback is then written as a
**replace**, so the user lands on the start page.

::: warning Without a listener, nothing is written
`hash_set( )` and `hash_replace( )` write only for an app that owns the hash.
With no `hash_attach_changed` listener registered, and under `hash_routing`,
the call writes nothing and the frontend says so in its log. Register the
listener first; the same roundtrip is fine. An app embedded in a page whose host
keeps the URL writes nothing either. The value is always the *whole* app hash
(`/detail`).
:::

Sample `Z2UI5_CL_SMP_APP_499` in the table below uses `hash_set`,
`hash_replace`, `hash_back` and the deep-link restore in one app.

### List and Detail in Two Classes

The app-owned hash also works across `nav_app_call( )`, without `hash_routing`.
Each class registers the listener in its own `view_display( )`. The URL then
names the record (`?app_start=zcl_list#/order/4711`) and never expires, and the
detail can ask before the browser's Back button discards an edit. After a direct
start on the link, Back leaves the page instead; guard that with
[`z2ui5:Dirty`](/cookbook/event_navigation/navigation/inner_app#leaving-with-unsaved-changes).

The list opens the detail for a deep link and for the browser's Forward button.
`detail_open( )` takes the key from
`` substring_after( val = client->get( )-s_config-hash sub = `/order/` ) `` and
calls `nav_app_call( )`; a row press takes the key from its event argument:

```abap
IF client->check_on_init( ) AND client->get( )-s_config-hash CS `/order/`.
  detail_open( ).
ELSEIF client->check_on_navigated( ).
  data_read( ).
  view_display( ).
ELSEIF client->check_on_event( `HASH_CHANGED` ).
  IF client->get( )-s_config-hash CS `/order/`.
    detail_open( ).
  ENDIF.
ENDIF.
```

The detail writes its key into the hash and leaves when the hash no longer names
a record:

```abap
IF client->check_on_init( ).
  data_read( ).
  view_display( ).
  client->hash_set( |/order/{ mv_id }| ).
ELSEIF client->check_on_event( `HASH_CHANGED` ).
  IF client->get( )-s_config-hash NS `/order/`.
    IF ms_order = ms_saved.
      client->nav_app_leave( ).
    ELSE.
      client->hash_set( |/order/{ mv_id }| ).   " put the URL back, then ask
      leave_question_display( ).
    ENDIF.
  ENDIF.
ENDIF.
```

The detail's own back button only steps back: the `HASH_CHANGED` that follows
leaves the app, or asks when there are edits. *Save* sets `ms_saved = ms_order`
first, and the answer *Leave* sets `ms_order = ms_saved`:

```abap
client->follow_up_action( val   = client->cs_event-hash_back
                          t_arg = VALUE #( ( `/` ) ) ).
```

## Which One to Pick

- **Back and Forward between your apps** — framework routing: one
  `hash_routing` call.
- **Back and Forward between the screens of one app** —
  `cs_event-hash_attach_changed` plus `hash_set( )` / `hash_replace( )` /
  `cs_event-hash_back`.
- **a list and a detail with a URL per record**, in one class or two - the
  app-owned hash as well.
- **one link that restores exactly this screen** —
  [App State](/cookbook/event_navigation/navigation/app_state).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Routing Mode FRESH (a New Instance) (A) | [`Z2UI5_CL_SMP_APP_468`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_468.clas.abap) |
| Routing Mode KEEP (Back to the State) (A) | [`Z2UI5_CL_SMP_APP_480`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_480.clas.abap) |
| App-Owned Routing (#/detail) (A) | [`Z2UI5_CL_SMP_APP_499`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_499.clas.abap) |

<!-- samples:end -->
