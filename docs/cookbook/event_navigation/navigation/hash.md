---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_468
  - z2ui5_cl_smp_app_480
  - z2ui5_cl_smp_app_499
description: The URL hash in abap2UI5 - the framework's app routing with its modes, an app that owns its own hash with hash_set, hash_replace and hash_back, and which of the three owners to pick.
---
# URL Hash and Routing

The URL hash is one string, and in abap2UI5 one owner may write it at a time.
There are three candidates:

| Owner | Turned on with | The hash then reads |
|---|---|---|
| **the framework's router** | `cs_event-hash_routing` | `#/app/<CLASS>/<DRAFT>` in mode `keep`, `#/app/<CLASS>` in mode `fresh` — one route per app on the stack |
| **your app** | `cs_event-hash_attach_changed` | whatever you write with `hash_set( )` — `#/detail`, a state of your own naming |
| **the app state** | `client->app_state_set_active( )` | `#/app/<CLASS>/<DRAFT>` — the router in mode `keep`, its drafts kept until they expire; see [App State](/cookbook/event_navigation/navigation/app_state) |

They are not additive: each claims the same hash. Decide once, per app; with
none of them, the app hash stays empty.

![The four URL modes - default, app state, hash routing, app-owned hash - and what reload, the Back button and a bookmark do in each](/cookbook/event_navigation/url-modes.svg)

::: tip The names follow UI5's
Everything on this page that touches the URL fragment is named after
`sap/ui/core/routing/HashChanger`, the UI5 class that reads and writes the
part of the URL after the `#`. So `hash_set( )` is `setHash`,
`hash_replace( )` is `replaceHash`, `cs_event-hash_attach_changed` is
`attachHashChanged`, and `cs_event-hash_back` is the `onNavBack` pattern.
`nav_*` keeps meaning real navigation between apps, `app_state_*` is the state
the URL carries.
:::

## Framework routing

By default, the browser's Back and Forward buttons leave the abap2UI5 page.
With framework routing, the URL hash names the running app and Back/Forward
move between your apps.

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

Once enabled, a forward navigation to another app (`client->nav_app_call`)
pushes a new route history entry — the routing equivalent of a UI5 `navTo`. The
browser Back button then returns to the calling app instead of leaving the page.

### Routing modes

The mode (see `cs_nav_mode`) decides how much of the running app the URL hash
carries — and therefore what Back/Forward, a reload, or a bookmark restores:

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

::: tip Back restores the calling app as the user left it
In `keep` mode, the calling app's route entry is advanced to the app draft saved
for it during the `nav_app_call`. Pressing Back therefore restores the calling
app **as the user left it** — including every bound value that changed on the
client since the last render and traveled to the backend with the triggering
event.
:::

::: warning Draft expiry
A `keep` route needs the app draft it names. Each save deletes the app's older
drafts except the newest two (`draft_keep_per_chain`), and the rest expire
after four hours (`draft_exp_time_in_hours`); both are
[User Exits](/advanced/extensibility/user_exits) fields. So a bookmark taken in
`keep` mode starts the app fresh once the user has worked on. Use the
[App State](/cookbook/event_navigation/navigation/app_state) for links that
must last. A draft also belongs to the user who created it: for anyone else the
route starts the app fresh.
:::

::: warning A `keep` restore enters through `check_on_navigated`, not `check_on_init`
Restoring a `keep` route (browser Back/Forward, a reload, a bookmark) loads the
app from its app draft and runs `main( )` with `client->check_on_navigated( )`
true — `check_on_init( )` stays false, the instance already exists. Render the
view in that branch (see
[App Structure](/cookbook/event_navigation/life_cycle#returning-from-a-sub-app-hits-check-on-navigated-not-check-on-init)),
in **every** app reachable through routing. An app that renders only on
`check_on_init( )` answers without a view: the browser keeps showing the
previous screen.
:::

### Navigating by route

There is no separate route-navigation event: `client->nav_app_call( )` **is**
the navigation, and with routing enabled it pushes the same route history
entry, so Back returns to the calling app.

```abap
client->nav_app_call( NEW zcl_sample_new_app( ) ).
```

## App-owned routing

The router gives you one route per *app*. With `cs_event-hash_attach_changed`
the URL follows the screens **inside** one app (a list and a detail, a wizard,
a FlexibleColumnLayout), as a UI5 router does: no hash on start, `#/detail`
while the user is on the detail page, and a browser Back button that switches
pages inside the *running* instance and restarts nothing.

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
edit of the address bar — fires the registered event. The hash the browser now
stands on rides along with that request, and with every other one:

```abap

IF client->check_on_event( `HASH_CHANGED` ).
  " the router's routeMatched: show the page the hash now names.
  " s_config-hash is the browser's raw location hash - `#/detail`,
  " and inside a launchpad the shell's own part stands in front of it
  check_detail = xsdbool( client->get( )-s_config-hash CS `/detail` ).
ENDIF.
```

Because `s_config-hash` arrives on *every* request, a cold start on `#/detail`
— a reload, a bookmark, a shared link — is the same read in `view_display( )`:
the render that follows starts on the detail page. A deep link needs no extra
branch.

### Stepping back

`cs_event-hash_back` is the in-app back button, and it guards the cold deep
link the way UI5's recommended `onNavBack` does — hand it a fallback hash:

```abap
)->a( n = `navButtonPress` v = client->follow_up_action(
          val   = client->cs_event-hash_back
          t_arg = VALUE #( ( `/` ) ) ) )
```

Normally that is one real `window.history.go(-1)`, and the resulting hash
change round-trips as the registered event. When *this page load* never
pushed a hash of its own — somebody opened `#/detail` directly — there is no
in-app step to take, and a plain Back would leave the app. The fallback is
then written as a **replace**, so the user lands on the start page.

::: warning Without a listener, nothing is written
`hash_set( )` and `hash_replace( )` write only for an app that owns the hash.
With no `hash_attach_changed` listener registered, and under `hash_routing`,
where the hash is the router's, the call writes nothing and the frontend says
so in its log. Register the listener first; the same roundtrip is fine. The
value is always the *whole* app hash (`/detail`), and the listener is also
what lets browser Back reach your app at all.
:::

Sample `Z2UI5_CL_SMP_APP_499` in the table below uses `hash_set`,
`hash_replace`, `hash_back` and the deep-link restore in one app.

## Which One to Pick

All three write the same hash, so the question is only who should own it:

- **routes for your apps** — framework routing. One `hash_routing` call, and
  `nav_app_call( )` / `nav_app_leave( )` become the navigation; nothing else to
  write, and Back/Forward walk the app stack.
- **screens inside one app** — `cs_event-hash_attach_changed` plus
  `hash_set( )` / `hash_replace( )` / `cs_event-hash_back`. The framework
  leaves the hash to the app.
- **one link that restores exactly this screen** — the router in mode `keep`,
  through [App State](/cookbook/event_navigation/navigation/app_state), which
  also keeps every app draft the URL showed until it expires.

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
