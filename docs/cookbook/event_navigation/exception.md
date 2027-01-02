---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_008
  - z2ui5_cl_smp_app_464
description: What happens when an exception escapes main( ) in abap2UI5 - the 500, the error dialog and the restart - and how to catch what can be predicted and show it as a message instead.
---
# Errors and Exceptions

An exception that leaves your `main` method ends the app with an error dialog.
Catch what you can predict and show it as a message instead. An exception from
the framework, or from a wrong app name in the URL, ends the same way.

## What Happens When One Escapes

1. **The roundtrip ends with HTTP 500.** No view is displayed and no model is
   sent. The database work of that roundtrip is rolled back, unless the app is
   stateful (see [Statefulness](/cookbook/expert_more/statefulness)). The
   response body carries the **whole exception chain**, with each entry's
   class, message, source position and attributes. Without the
   [roundtrip monitor](/configuration/monitoring), that body is the only record
   of the error.
2. **The browser shows the error dialog.** An *Application Error* dialog
   shows a short preview of the message. It offers **Details** and **Copy** for
   the full text and **Restart** to start over. Escape does not close it. When
   UI5 cannot render that dialog, a plain overlay takes its place:
   *Application Error - Please Restart The App*, with **Refresh** / **Logout**.
3. **The app is over.** The dialog has no *continue* button. After the restart
   the app starts from its first screen. One exception: when the id of its
   [app draft](/get_started/glossary) is in the URL, the app comes back to
   where it was. That is the case with the
   [app state](/cookbook/event_navigation/navigation/app_state) or with hash
   routing in `keep` mode.

Other failures show the same dialog with a difference:

| Failure | The dialog |
|---|---|
| The app draft is gone: after four idle hours by default, or after a logon as another user | says *Session expired - restart the app* |
| The server cannot be reached, or a gateway answers 502 or 503 | also offers **Retry**, which sends the same request again |
| A gateway timeout (504), or no response within 600 seconds | says that the server may still have processed the action; no **Retry** |
| A short dump, e.g. `ASSERT 1 = 2` | shows the message taken from the application server's own 500 page |

```abap
METHOD z2ui5_if_app~main.

    " uncaught: the roundtrip ends in a 500 and the overlay
    RAISE EXCEPTION TYPE cx_sy_itab_line_not_found.

ENDMETHOD.
```

::: warning The details are on by default, and are meant to be turned off
The body carries class and DDIC names, source positions and the system context
of the failure. On a production system, set `check_hide_error_details` in
`set_config_http_post` of the [user exit](/advanced/extensibility/user_exits).
The body is then a bare `Internal Server Error`, and the error dialog shows one
plain sentence and **Restart**, without **Details** and **Copy**.
:::

## Handling It Yourself

Catch what you can predict where it happens - a division by zero, a failed
conversion, a locked object, a service that is not there - and show it as a
message. The app stays on screen and the user can carry on:

```abap
CLASS zcl_sample_exception DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_exception IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Exception`

                  )->tag( `Button`
                      )->a( n = `text`  v = `divide by zero`
                      )->a( n = `press` v = client->_event( `DIVIDE` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `DIVIDE` ).
      TRY.
          DATA(lv_val) = 1 / 0.
        CATCH cx_root INTO DATA(lx).
          client->message_box_display( lx ).
      ENDTRY.
    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

`message_box_display( )` takes the exception object directly and reads the text
out of it. It does the same for `sy` and for a BAPI return table: see
[Message](/cookbook/translation_messages/message#sy-bapiret-cx-root).

Put a `TRY` in these two places even when you can only skip the value:

- **inside a loop over user data**, so that one bad row does not stop the rest;
- **around values you compute for the view**, so that one failed conversion
  does not cost the whole screen.

## When It Is Not an Exception at All

Many abap2UI5 failures raise nothing: a binding path with a typo, a control
name UI5 does not know, an aggregation that rejects its child. The roundtrip
succeeds with a 200, and the screen is wrong — empty, half-rendered, or showing
a stale value. See [Common Failures](/cookbook/troubleshooting/common_failures),
and run the [linter](/advanced/linter), which finds many of them.

For failures of EML (`FAILED` / `REPORTED`, `cx_abap_behv`,
`cx_abap_lock_failure`), see the [EML](/cookbook/eml_cds_sql/eml) page.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| MessageBox from SY, BAPIRET2 or Exception | [`Z2UI5_CL_SMP_APP_008`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_008.clas.abap) |
| Uncaught Error and Error Popup | [`Z2UI5_CL_SMP_APP_464`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_464.clas.abap) |

<!-- samples:end -->
