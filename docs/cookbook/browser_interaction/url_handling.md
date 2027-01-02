---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_073
  - z2ui5_cl_smp_app_316
  - z2ui5_cl_smp_app_492
description: Read a start parameter, the query string and the launchpad startup parameters, open a URL in a new tab, redirect, start a mail or a phone call, add a history entry, and log out.
---
# URL Handling

Read parameters from the current URL, open links, start a mail or a call, and
manage the browser history.

## Read URL Parameters

`client->get_start_param( )` returns one start parameter by name, however the
app was started:
```abap
DATA(lv_order) = client->get_start_param( `SalesOrder` ).
```

The first of these sources that has a value wins:

1. the query string of the page: `?SalesOrder=4711`
2. the startup parameters of a launchpad target mapping
3. the query of the launchpad intent in the hash:
   `#SalesOrder-display?SalesOrder=4711`

- The name is not case-sensitive.
- A value from the URL is not percent-decoded.
- The result is empty when no source has the parameter.
- The result is the same on every roundtrip and in every app the user navigates
  to.
- An app embedded in a page of another app gets only the startup parameters its
  host passes.

The sources themselves are in `client->get( )`:

- `s_config-search` is the raw query string of the page
  (`?app_start=…&sap-client=…`). `s_config-origin`, `-pathname` and `-hash` are
  the other parts of the browser location.
- `t_comp_params` is a name/value table of the startup parameters, with all
  values of a parameter that has several. It also holds the `--param` entries
  of the [Excel add-in's manifest](/integration/excel#the-manifest).

```abap
DATA(lv_search) = client->get( )-s_config-search.
DATA(lt_params) = client->get( )-t_comp_params.
```

## Open a New Tab
Use the frontend action `open_new_tab`:
```abap
DATA(lv_url) = `/sap/bc/z2ui5?app_start=z2ui5_cl_my_report`.
client->follow_up_action(
    val   = client->cs_event-open_new_tab
    t_arg = VALUE #( ( lv_url ) ) ).
```

The URL has to be on the app's own origin. The frontend refuses any other with
an error message; the same holds for `location_reload`. For an external site use
`urlhelper` with `REDIRECT`, which accepts any `http` or `https` address:
```abap
client->follow_up_action(
    val   = client->cs_event-urlhelper
    t_arg = VALUE #( ( `REDIRECT` )
                     ( `{"URL":"https://www.abap2UI5.org","NEW_WINDOW":true}` ) ) ).
```

## Mail, SMS and Phone Links

Three more methods of `urlhelper` open the device's mail client, messaging app
or phone app with the fields filled in. The second argument is one structure
with the fields as upper-case components. Pass it as JSON or as the binding of a
bound structure:

| Method | Fields |
|---|---|
| `TRIGGER_EMAIL` | `EMAIL`, `SUBJECT`, `BODY`, `CC`, `BCC`, `NEW_WINDOW` |
| `TRIGGER_SMS` | `TEL`, `TEXT`, `NEW_WINDOW` |
| `TRIGGER_TEL` | `TEL` |

```abap
" PUBLIC SECTION
TYPES: BEGIN OF ty_s_mail,
         email   TYPE string,
         subject TYPE string,
         body    TYPE string,
       END OF ty_s_mail.
DATA ms_mail TYPE ty_s_mail.

" in the handler
ms_mail = VALUE #( email = `service@example.com` subject = |Order { mv_order }| body = `Please check.` ).
client->follow_up_action(
    val   = client->cs_event-urlhelper
    t_arg = VALUE #( ( `TRIGGER_EMAIL` )
                     ( |${ client->_bind( ms_mail ) }| ) ) ).
```

A line break is allowed in `BODY` and `TEXT` only; in any other field the
frontend refuses the call. To send a mail from ABAP, see
[E-Mail](/cookbook/expert_more/email).

## Browser History

`client->hash_set( )` pushes a new URL hash into the browser history. The state
becomes bookmarkable, and the Back button steps through the pushed states. The
app first has to register a listener with `cs_event-hash_attach_changed`. The
value is the whole app hash:

```abap
client->follow_up_action( val   = client->cs_event-hash_attach_changed
                          t_arg = VALUE #( ( `HASH_CHANGED` ) ) ).
client->hash_set( `/detail` ).
```

Without the listener nothing is written, and the browser console says so.
[URL Hash and Routing](/cookbook/event_navigation/navigation/hash#app-owned-routing)
also covers `hash_replace( )`, which writes *without* a history entry, and
`cs_event-hash_back`, which steps back from ABAP.

## All Three in One App

```abap
CLASS zcl_sample_url DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    DATA mv_search TYPE string.
    DATA mv_hash   TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_url IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      mv_search = client->get( )-s_config-search.
      mv_hash   = client->get( )-s_config-hash.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `URL Handling`

                  )->tag( `Label`
                      )->a( n = `text` v = `the query string this app was started with:`
                  )->tag( `Text`
                      )->a( n = `text` v = client->_bind( mv_search )
                  )->tag( `Label`
                      )->a( n = `text` v = `the hash the browser stands on:`
                  )->tag( `Text`
                      )->a( n = `text` v = client->_bind( mv_hash )
                  )->tag( `Button`
                      )->a( n = `text`  v = `open the report in a new tab`
                      )->a( n = `press` v = client->follow_up_action(
                                               val   = client->cs_event-open_new_tab
                                               t_arg = VALUE #( ( `/sap/bc/z2ui5?app_start=z2ui5_cl_my_report` ) ) )
                  )->tag( `Button`
                      )->a( n = `text`  v = `push a history entry`
                      )->a( n = `press` v = client->_event( `PUSH` ) ).

      client->view_display( view->stringify( ) ).

      " the app owns the hash from here on; registered with every render
      client->follow_up_action( val   = client->cs_event-hash_attach_changed
                                t_arg = VALUE #( ( `HASH_CHANGED` ) ) ).

    ELSEIF client->check_on_event( `PUSH` ).
      client->hash_set( `/detail` ).
      mv_hash = `#/detail`.
      client->message_toast_display( `pushed - the browser Back button now has a step to take` ).

    ELSEIF client->check_on_event( `HASH_CHANGED` ).
      " browser Back or Forward: the hash the browser now stands on
      mv_hash = client->get( )-s_config-hash.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

The button for the new tab needs no roundtrip, because the call is in the view
attribute. After *push a history entry*, the browser's Back button fires
`HASH_CHANGED`, and the app shows the hash it is back on.

## Logout

`cs_event-system_logout` logs the user off: with the launchpad's own logout
inside the shell, with the ICF logoff otherwise. A same-origin URL as the first
argument replaces both and has to end the session itself, see
[Logout](/configuration/logout).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Open a URL in a New Tab (A) | [`Z2UI5_CL_SMP_APP_073`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_073.clas.abap) |
| Open Mail, Phone and SMS Links (A) | [`Z2UI5_CL_SMP_APP_316`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_316.clas.abap) |
| Reload the Page (A) | [`Z2UI5_CL_SMP_APP_492`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_492.clas.abap) |

<!-- samples:end -->
