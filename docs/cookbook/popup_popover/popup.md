---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_012
  - z2ui5_cl_smp_app_009
  - z2ui5_cl_smp_app_161
  - z2ui5_cl_smp_app_170
  - z2ui5_cl_smp_app_470
description: Popups in abap2UI5 - a dialog built as a UI5 fragment in ABAP, the flow logic behind opening and closing it, and popups as separate apps.
---
# Popup

A popup is a modal dialog over the view. The app builds it as XML of its own and
shows it with `client->popup_display( )`.

| I want to… | Section |
| --- | --- |
| show a dialog and close it again | [Open and Close a Popup](#open-and-close-a-popup) |
| ask a yes/no question or show a message | [Just a Question? Use a Message Box](#just-a-question-use-a-message-box) |
| reuse one popup in several apps and get its answer | [A Reusable Popup as Its Own Class](#separated-app) |
| open a popup from a popup | [One Popup at a Time](#one-popup-and-what-closes-it) |

## Open and Close a Popup

An event opens the popup, and an event from inside the popup closes it. The
popup is built like a view, with two differences: its root is a
`FragmentDefinition`, and it is shown with `popup_display( )` instead of
`view_display( )`:

```abap
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `abap2UI5 - Popups`

                  )->tag( `Button`
                      )->a( n = `text`  v = `open the popup`
                      )->a( n = `press` v = client->_event( `POPUP_OPEN` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `POPUP_OPEN` ).

      DATA(popup) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `FragmentDefinition` ns = `core`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:core` v = `sap.ui.core`

              )->ele( `Dialog`
                  )->a( n = `title` v = `Popup`

                  )->tag( `Text`
                      )->a( n = `text` v = `this is a text in a popup`
                  )->tag( `Button`
                      )->a( n = `text`  v = `close`
                      )->a( n = `press` v = client->_event( `POPUP_CLOSE` ) ).

      client->popup_display( popup->stringify( ) ).

    ELSEIF client->check_on_event( `POPUP_CLOSE` ).

      client->popup_destroy( ).

    ENDIF.

  ENDMETHOD.
```

`client->popup_destroy( )` closes the popup. The view behind it stays as it is.

- **Staying open.** An event leaves the popup open unless its handler closes it
  or sends a new main view. A Save handler that finds an input error shows a
  message and does not call `popup_destroy( )`.
- **Closing without a roundtrip.** With
  `client->follow_up_action( val = client->cs_event-popup_close )` as the
  `press` of a button, the browser closes the popup by itself.
- **Escape** closes the popup in the browser as well, and `main` does not run.
  An app that has to know binds the dialog's `afterClose` to an event. It
  fires when the user closes the dialog, not when the app does.
- **Input.** `_bind( )` works as in a view. What the user typed reaches the
  attribute with the next event fired **inside the popup**. A popup closed
  with `popup_close` or Escape drops it. So an *OK* button needs an event even
  when its branch only calls `popup_destroy( )`. The linter reports such a
  branch as `close-only-roundtrip`; a comment in it says that the roundtrip is
  on purpose.
- **Changed data.** When a handler changes a bound attribute while the popup
  is open, the new value appears in it. No call is needed.

## Just a Question? Use a Message Box

A message, a confirmation or a yes/no question needs no XML:
`client->message_box_display( )` shows it, and the answer arrives as a backend
event. [Message](/cookbook/translation_messages/message#the-parameters-of-message-box-display)
lists the parameters. Build a `Dialog` of your own when the popup holds input
fields or a table.

## A Reusable Popup as Its Own Class {#separated-app}

A popup that several apps need goes into a class of its own, an ordinary
`z2ui5_if_app`. The caller starts it with
[navigation](/cookbook/event_navigation/navigation/inner_app), like any other
app. It differs from a normal app in two points: it calls `popup_display( )`
instead of `view_display( )`, and it ends with `nav_app_leave( )`, which
closes the popup and hands control back to the caller. (The example asks a
plain question only to be short. For that, use the message box above.) Started
on its own it has no question and no caller to return to: start it from the
caller below.

![The caller sets the question and calls the popup class, the popup displays and leaves, the caller runs again and reads the answer from the popup instance](/cookbook/popup_popover/popup-return.svg)

```abap
CLASS zcl_sample_confirm DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    DATA mv_question TYPE string.

    METHODS confirmed
      RETURNING
        VALUE(result) TYPE abap_bool.

  PROTECTED SECTION.
    DATA mv_confirmed TYPE abap_bool.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_confirm IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(popup) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `FragmentDefinition` ns = `core`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:core` v = `sap.ui.core`

              )->ele( `Dialog`
                  )->a( n = `title`      v = `Please confirm`
                  )->a( n = `afterClose` v = client->_event( `CANCEL` )

                  )->tag( `Text`
                      )->a( n = `text` v = client->_bind( mv_question )

                  )->ele( `buttons`
                      )->tag( `Button`
                          )->a( n = `text`  v = `OK`
                          )->a( n = `press` v = client->_event( `CONFIRM` )
                      )->tag( `Button`
                          )->a( n = `text`  v = `Cancel`
                          )->a( n = `press` v = client->_event( `CANCEL` ) ).

      client->popup_display( popup->stringify( ) ).
    ELSEIF client->check_on_event( `CONFIRM` ).
      mv_confirmed = abap_true.
      client->nav_app_leave( ).
    ELSEIF client->check_on_event( `CANCEL` ).
      mv_confirmed = abap_false.
      client->nav_app_leave( ).
    ENDIF.

  ENDMETHOD.

  METHOD confirmed.

    result = mv_confirmed.

  ENDMETHOD.
ENDCLASS.
```

`afterClose` covers Escape. Without it, Escape closes the dialog in the browser
only: the popup app stays the running app, and the buttons of the caller
behind it do nothing.

The caller sets the question, calls `nav_app_call( )` with the instance, and
reads the answer from the same instance on the return:

```abap
IF client->check_on_event( `DELETE` ).
  DATA(lo_confirm) = NEW zcl_sample_confirm( ).
  lo_confirm->mv_question = `Delete this entry?`.
  client->nav_app_call( lo_confirm ).
ELSEIF client->check_on_navigated( ).
  IF client->check_on_nav_back( ).
    " back from the popup: get_app_prev( ) is the instance that just left
    DATA(lo_prev) = CAST zcl_sample_confirm( client->get_app_prev( ) ).
    IF lo_prev->confirmed( ) = abap_true.
      delete_entry( ).
    ENDIF.
  ENDIF.
  view_display( ).
ENDIF.
```

- The popup keeps its answer in an **attribute** of its own instance. No view
  binds it, so it stays protected and the caller reads it through
  `confirmed( )`.
- `check_on_nav_back( )` (from 1.151.0 on) is true only on the roundtrip on
  which the caller gets the screen back from an app it called, not on the
  first start and not on a restore.
- On that roundtrip `get_app_prev( )` is the popup instance.

A caller with several popups, or several purposes for one popup, names the
purpose in the call and reads it back on the return:

```abap
client->nav_app_call( app = lo_confirm
                      tag = `DELETE` ).

" on the roundtrip the popup comes back on
CASE client->get_nav_tag( ).
  WHEN `DELETE`.
    " ...
ENDCASE.
```

The popup class does not see the tag.
[Navigation](/cookbook/event_navigation/navigation/inner_app) has the details
of both calls.

The popup can also hand the answer over when it leaves:
`nav_app_leave( event = … r_data = … )` gives the caller an event name and
the data. Use it when the caller has to tell "returned with a result" from
"just returned".
[Handing a Result Back](/cookbook/event_navigation/navigation/inner_app#handing-a-result-back)
shows both sides.

## One Popup at a Time {#one-popup-and-what-closes-it}

The frontend shows **one** popup: a second `popup_display( )` replaces the
first. To return to the first popup, display it again when the second one
closes, as sample `Z2UI5_CL_SMP_APP_161` does. The same holds for popovers;
one popup and one popover can be open together.

A new **main view** closes both. A handler that calls `view_display( )` and
wants the popup to stay calls `popup_display( )` again in the same roundtrip.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Ways to Open a Dialog (A) | [`Z2UI5_CL_SMP_APP_012`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_012.clas.abap) |
| Value Help: Suggestions and F4 Dialog | [`Z2UI5_CL_SMP_APP_009`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_009.clas.abap) |
| Dialog inside a Dialog | [`Z2UI5_CL_SMP_APP_161`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_161.clas.abap) |
| Navigate between Dialogs (NavContainer) (A) | [`Z2UI5_CL_SMP_APP_170`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_170.clas.abap) |
| Element Binding to the Selected Row (A) | [`Z2UI5_CL_SMP_APP_470`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_470.clas.abap) |

<!-- samples:end -->
