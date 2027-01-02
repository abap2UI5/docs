---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_498
description: The app state in abap2UI5 - app_state_set_active( ) puts the id of the current state into the URL so a reload, a bookmark or a shared link restores the screen exactly, and app_state_get_href( ) composes that link.
---
# App State, Share, Bookmark

The app state is a link that restores an app **exactly as it stands** — every
value the user has typed, the row they selected, the tab they opened — as a
standard UI5 app does with `sap-xapp-state`. `client->app_state_set_active( )`
puts the id of the current state in the URL and advances it on every
roundtrip. The link works for the same user only, four hours by default.

```abap
METHOD z2ui5_if_app~main.

  IF client->check_on_navigated( ).
    client->app_state_set_active( ).
    view_display( ).
  ENDIF.

ENDMETHOD.
```

A reload, a bookmark, or that URL opened in another tab or on another device
comes back to this app with that state.
`client->app_state_set_active( abap_false )` switches the URL tracking off
again. Call it in every app that needs it: an app reached from here with
`nav_app_call( )` takes over the route in the URL, but not the protection of
its older drafts described below.

An example URL: <br>
`.../sap/bc/z2ui5?sap-client=001&app_start=z2ui5_cl_smp_app_004#/app/Z2UI5_CL_SMP_APP_004/024251849E5A1EDFB1DAE2C97C8CE8C2`

A link of the former format, `#/z2ui5-xapp-state=<id>`, is read no more and
starts the app fresh.

The state container is the [app draft](/get_started/glossary) the framework
saves on every roundtrip anyway, as
[Statefulness](/cookbook/expert_more/statefulness) describes; the URL only
carries its id. Once the draft expires, the link no longer restores anything.
The lifetime is `draft_exp_time_in_hours` in the
[User Exits](/advanced/extensibility/user_exits), four hours by default.
Within it every link stays good: the per-save cleanup of older drafts
(`draft_keep_per_chain`) skips an app with an active app state. The cost is
that such an app keeps one draft per roundtrip until they expire.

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
composed in the backend, whether or not the app state is active. The app can
copy it, show it in an `Input`, or render it as a QR code for the same user's
phone. Opened by another user it starts the app fresh; to share a *record*,
link the app with a
[start parameter](/cookbook/browser_interaction/url_handling#read-url-parameters)
instead:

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
is a normal event, and the link includes what the user has just typed.
:::

## What the Link Restores

The link restores the app draft: every attribute comes back as it was saved,
a list the app had read included. An app that must show current data reads it
again in its `check_on_navigated( )` branch, and repeats its authorization
checks there.

The framework binds every app draft to its owner. When another user opens the
link, the app starts fresh with a toast, as if the app draft had expired. A
leaked link shows nobody else the screen.

::: warning A restored state enters through `check_on_navigated`
Opening an app-state link loads the app from its app draft and runs `main( )`
with `client->check_on_navigated( )` true and `check_on_init( )` false. Display
the view in the `check_on_navigated( )` branch, which covers the first start as
well, or the link opens a blank page:
[App Structure](/cookbook/event_navigation/life_cycle#returning-from-a-sub-app-hits-check-on-navigated-not-check-on-init).
:::

::: warning It claims the app hash
The app state is framework routing, and an app that owns its own hash writes
the URL as well — both want the same string. Use one of them per app; see
[URL Hash and Routing](/cookbook/event_navigation/navigation/hash).
:::

## Bookmarking

The same URL works as a bookmark, with the same limit: once the app draft has
expired, it opens the app, not the state. To make bookmarks last longer, raise
`draft_exp_time_in_hours` in the
[user exit](/advanced/extensibility/user_exits).

## App State or a Route?

The difference is what the link restores:

| | restores |
|---|---|
| [URL Hash and Routing](/cookbook/event_navigation/navigation/hash), routing mode `fresh` | the app, started clean |
| [URL Hash and Routing](/cookbook/event_navigation/navigation/hash), routing mode `keep` | the app on the stack, as the user left it |
| [URL Hash and Routing](/cookbook/event_navigation/navigation/hash), app-owned | the screen *inside* the app the hash names |
| **App state** | the exact roundtrip — this app, this input, this selection |

The app state *is* routing in mode `keep`, with one addition: its app drafts
are kept until they expire, so every URL the browser showed stays good. Plain
`keep` routing keeps only the last few, which is enough for Back and Forward.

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
