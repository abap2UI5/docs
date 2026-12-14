---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_498
description: The app state in abap2UI5 - app_state_set_active( ) puts the id of the current state into the URL so a reload, a bookmark or a shared link restores the screen exactly, and app_state_get_href( ) composes that link.
---
# App State, Share, Bookmark

A link that restores an app **exactly as it stands** — every value the user has
typed, the row they selected, the tab they opened — not just the app it was.
That is the app state, and it is the same thing a standard UI5 app does with
`sap-xapp-state`: `client->app_state_set_active( )` puts the id of the current
state in the URL, and it is advanced on every roundtrip. It does so as
[routing](/cookbook/event_navigation/navigation/hash) in mode `keep`: the URL
is the route `#/app/<CLASS>/<DRAFT>`.

```abap
METHOD z2ui5_if_app~main.

  IF client->check_on_navigated( ).
    client->app_state_set_active( ).
    view_display( ).
  ENDIF.

ENDMETHOD.
```

From then on the URL carries the id of the current state. A reload, a
bookmark, or that URL opened in another tab or on another device comes back to
this app with that state. This works for the same user only: an
[app draft](/get_started/glossary) belongs to the user who created it, so the
URL in somebody else's browser starts the app fresh.
`client->app_state_set_active( abap_false )` switches the URL tracking off
again.

An example URL: <br>
`.../sap/bc/z2ui5?sap-client=001&app_start=z2ui5_cl_smp_app_004#/app/Z2UI5_CL_SMP_APP_004/024251849E5A1EDFB1DAE2C97C8CE8C2`

Links of the former format, `#/z2ui5-xapp-state=<id>`, are still restored, and
the app goes on with the route.

**Nothing extra is stored for this.** The framework already saves the app
draft between two roundtrips, as
[Statefulness](/cookbook/expert_more/statefulness) describes. That app draft
*is* the state container. The app state only puts its id in the URL, where a
browser can keep it. The hash value is a server-side key that points at the app
draft, so the only cost is a hash that changes. The limit is the lifetime of
the app draft: once it expires, the link no longer restores anything. The
lifetime is `draft_exp_time_in_hours` in the
[User Exits](/advanced/extensibility/user_exits), four hours by default.
Within that lifetime every link stays good: the per-save cleanup of older
drafts (`draft_keep_per_chain`) leaves an app with an active app state alone,
because its URL names every draft.

## A Complete App

```abap
CLASS zcl_sample_app_state DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mv_quantity TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_app_state IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->tag( `Label`
                      )->a( n = `text` v = `quantity`
                  )->tag( `Input`
                      )->a( n = `value` v = client->_bind( mv_quantity )
                  )->tag( `Button`
                      )->a( n = `text`  v = `post with state`
                      )->a( n = `press` v = client->_event( `BUTTON_POST` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `BUTTON_POST` ).
      client->message_toast_display( `data updated and url adjusted` ).
      client->app_state_set_active( ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

Type something, press the button, and watch the address bar: the id in the hash
advances with every roundtrip, and each one restores what was on screen when it
was written.

## Getting the Link

`client->app_state_get_href( )` returns the absolute link to the current state,
composed in the backend. The app owns that string, so it can do anything with
it — copy it, show it in an `Input` the user can select, mail it, render it as
a QR code:

```abap
CLASS zcl_sample_share DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mv_quantity TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_share IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Shell`
                  )->ele( `Page`

                      )->tag( `Label`
                          )->a( n = `text` v = `quantity`
                      )->tag( `Input`
                          )->a( n = `value` v = client->_bind( mv_quantity )
                      )->tag( `Button`
                          )->a( n = `text`  v = `share`
                          )->a( n = `press` v = client->_event( `BUTTON_POST` ) ).

      client->view_display( view->stringify( ) ).
    ELSEIF client->check_on_event( `BUTTON_POST` ).

      client->follow_up_action( val   = z2ui5_if_client=>cs_event-clipboard_copy
                                t_arg = VALUE #( ( client->app_state_get_href( ) ) ) ).
      client->message_toast_display( `clipboard copied` ).
    ENDIF.
  ENDMETHOD.
ENDCLASS.
```

The link is **launchpad-safe**: the shell hash of the page survives in it, so
opened from a Fiori Launchpad it lands in this app with this state instead of
on the launchpad home page.

::: tip It costs a roundtrip, and that is usually what you want
`app_state_get_href( )` is a backend method, so a *Share* button that calls it
is a normal event. That is the useful shape: whatever has to be saved before
the link is worth sharing is saved in the same roundtrip, and the composed link
can be shown as well as copied.
:::

## What the Link Restores

The browser sends the state id back with its first request, and the framework
loads the app from that app draft. The screen comes back as it was — the same
input values, the same selection — because that is what the app draft holds.

It works only for the user the app draft belongs to. The framework binds
every app draft to its owner. When another user opens the link, the app starts
fresh, exactly as if the app draft had expired. A leaked link shows nobody else
the screen.

The link does **not** carry anything the app read from outside itself. A
`SELECT` runs again on the restore, so a list is refreshed, not frozen.
Authorizations are checked as they stand now. An app-state link is a link to a
*screen*, not a copy of the data on it.

::: warning A restored state enters through `check_on_navigated`
Opening an app-state link loads the app from its app draft and runs `main( )`
with `client->check_on_navigated( )` true — `check_on_init( )` stays false,
because the instance already existed when the link was made. Display the view in
that branch, or the link opens to whatever the browser was showing before.
`check_on_navigated( )` covers the first start as well, so it is the complete
display condition on its own. Same rule as everywhere else:
[App Structure](/cookbook/event_navigation/life_cycle#returning-from-a-sub-app-hits-check-on-navigated-not-check-on-init).
:::

::: warning It claims the app hash
The app state is framework routing, and an app that owns its own hash writes
the URL as well — both want the same string. Use one of them per app; see
[URL Hash and Routing](/cookbook/event_navigation/navigation/hash).
:::

## Bookmarking

The same URL works as a bookmark, with the same limit: the server keeps the
app draft behind it for a configurable time, four hours by default. A bookmark
older than that opens the app, not the state — see the
[draft service](https://github.com/abap2UI5/abap2UI5/blob/main/src/01/01/z2ui5_cl_ui5_srv_draft.clas.abap)
source and the `draft_exp_time_in_hours`
[user exit](/advanced/extensibility/user_exits).

## App State or a Route?

They answer different questions, and the difference is what the link restores:

| | restores |
|---|---|
| [URL Hash and Routing](/cookbook/event_navigation/navigation/hash), routing mode `fresh` | the app, started clean |
| [URL Hash and Routing](/cookbook/event_navigation/navigation/hash), routing mode `keep` | the app on the stack, as the user left it |
| [URL Hash and Routing](/cookbook/event_navigation/navigation/hash), app-owned | the screen *inside* the app the hash names |
| **App state** | the exact roundtrip — this app, this input, this selection |

The app state *is* routing in mode `keep`, with one addition: the app drafts
of an app with an active app state are kept until they expire, so every URL
the browser showed stays good. Plain `keep` routing keeps only the last few,
which is enough for Back and Forward. Use the app state when a link has to
bring the user back to the same thing: after a reload, from a bookmark, or on
another device.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| App State, Bookmark and Share (A) | [`Z2UI5_CL_SMP_APP_498`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_498.clas.abap) |

<!-- samples:end -->
