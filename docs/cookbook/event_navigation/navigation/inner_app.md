---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_024
  - z2ui5_cl_smp_app_488
  - z2ui5_cl_smp_app_279
description: Navigation inside abap2UI5 - switching views within one class, calling another app class with nav_app_call( ), returning with nav_app_leave( ) and handing a result back to the caller.
---
# Navigating Between Apps

Switch screens within one app class, or call another app class and return from
it. The browser stays on the same page. To open another *Fiori* app from the
launchpad, see [Launchpad Navigation](/cookbook/event_navigation/navigation/cross_app).

## Within One Class

Two screens that share their data belong in one class. An attribute remembers
which screen is shown, the events change it, and `view_display( )` builds the
view that matches:

```abap
CLASS zcl_sample_two_screens DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
    DATA client    TYPE REF TO z2ui5_if_client.
    DATA mv_screen TYPE string VALUE `LIST`.

    METHODS view_display.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_two_screens IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    me->client = client.

    IF client->check_on_navigated( ).
      view_display( ).

    ELSEIF client->check_on_event( `SHOW_DETAIL` ).
      mv_screen = `DETAIL`.
      view_display( ).

    ELSEIF client->check_on_event( `BACK` ).
      mv_screen = `LIST`.
      view_display( ).

    ENDIF.

  ENDMETHOD.

  METHOD view_display.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc` ).

    IF mv_screen = `LIST`.
      view->ele( `Page`
          )->a( n = `title` v = `List`
          )->tag( `Button`
              )->a( n = `text`  v = `show the detail`
              )->a( n = `press` v = client->_event( `SHOW_DETAIL` ) ).
    ELSE.
      view->ele( `Page`
          )->a( n = `title`          v = `Detail`
          )->a( n = `showNavButton`  v = `true`
          )->a( n = `navButtonPress` v = client->_event( `BACK` )
          )->tag( `Text`
              )->a( n = `text` v = `the second screen of the same class` ).
    ENDIF.

    client->view_display( view->stringify( ) ).

  ENDMETHOD.
ENDCLASS.
```

## Between App Classes

![Three states of the stack: the list alone, the detail on top while the list waits as an app draft, and the list again after the detail left](/cookbook/event_navigation/stack.svg)

To call another app class, create an instance and hand it to `nav_app_call( )`.
The call belongs **inside an event branch**. A `nav_app_call( )` that runs on
every call of `main` starts the other app again on every return:
```abap
ELSEIF client->check_on_event( `OPEN_DETAIL` ).
  DATA(lo_app) = NEW zcl_sample_new_app( ).
  client->nav_app_call( lo_app ).
```
The called app, the *sub-app*, returns to its caller with `nav_app_leave( )`,
again from an event branch:
```abap
ELSEIF client->check_on_event( `BACK` ).
  client->nav_app_leave( ).
```
A back button that only leaves needs no event branch. `main` of the sub-app
does not run on that press, so keep the event branch when something has to be
checked or saved first:
```abap
)->a( n = `showNavButton`  b = client->check_app_prev_stack( )
)->a( n = `navButtonPress` v = client->_event_nav_app_leave( )
```
To read data from the sub-app, cast it on the way back. `mv_input` is a public
attribute of that class. `check_on_nav_back( )` is true only on the roundtrip on
which an app it called - a popup app included - hands the screen back. An app
that calls several classes has to
[tell the returns apart](#telling-returns-apart) before it casts:
```abap
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
        IF client->check_on_nav_back( ).
            DATA(lo_called_app) = CAST zcl_sample_new_app( client->get_app_prev( ) ).
            client->message_box_display( `Input made in the previous app:` && lo_called_app->mv_input ).
        ENDIF.
        view_display( ).
    ENDIF.

ENDMETHOD.
```
::: warning Re-display your view on return
When the sub-app displayed a view of its own, the browser still shows it after
`nav_app_leave( )`. Call `view_display( )` again in the `check_on_navigated( )`
branch. Your attributes are unchanged, so nothing has to be read again. See
[App Structure](/cookbook/event_navigation/life_cycle#returning-from-a-sub-app-hits-check-on-navigated-not-check-on-init).
:::
Called **with** an app instance, `nav_app_leave( )` replaces the current app
with the given one. The `nav_app_leave( )` of the new app then returns to the
app that had called the replaced one:
```abap
ELSEIF client->check_on_event( `NEXT` ).
  DATA(lo_app) = NEW zcl_sample_new_app( ).
  client->nav_app_leave( lo_app ).
```
::: tip
This mirrors the classic `call screen` and `leave to screen` behavior.
:::

Set the input of the other app on its public attributes before you pass it to
`nav_app_call( )` or `nav_app_leave( )`. An unbound reference raises
`NAV_APP_TARGET_NOT_BOUND`, and the roundtrip ends in the error dialog.

A plain `nav_app_leave( )` with nothing to return to is dropped, and this app
keeps the screen. That is the case in a root app, and when the caller's
[app draft](/get_started/glossary) has expired (a toast says so). Guard it with
`check_app_prev_stack( )`.

An app started directly by a link has no caller. To give it a way back all the
same, open the list instead:

```abap
IF client->check_app_prev_stack( ).
  client->nav_app_leave( ).
ELSE.
  client->nav_app_leave( NEW zcl_list( ) ).
ENDIF.
```

### Handing a Result Back

Instead of letting the caller read its attributes, the sub-app can hand the
result over with `nav_app_leave( event = … r_data = … )`. The caller finds the
name in `client->get( )-event` and a reference to a copy of the data in
`client->get( )-r_event_data`. `check_on_navigated( )` is true on that roundtrip
too, so ask for the event **inside** that branch; an `ELSEIF` with
`check_on_event( )` below it is never reached:

```abap
" in the sub-app
ELSEIF client->check_on_event( `CONFIRM` ).
  client->nav_app_leave( event  = `DATA_CONFIRMED`
                         r_data = ms_result ).
```

```abap
" in the caller
IF client->check_on_navigated( ).
  DATA(ls_get) = client->get( ).
  IF ls_get-event = `DATA_CONFIRMED`.
    ASSIGN ls_get-r_event_data->* TO FIELD-SYMBOL(<s_result>).
    ms_result = <s_result>.
  ENDIF.
  view_display( ).
ENDIF.
```

`ms_result` has the same type in both classes. `Z2UI5_CL_SMP_APP_488` is the
complete example.

### Telling Returns Apart

An app that calls one class for several purposes, such as one popup app for two
fields, names the purpose in the call with `tag` and reads it with
`get_nav_tag( )` when the called app returns. On every other roundtrip the tag
is empty. The called app never sees it:

```abap
ELSEIF client->check_on_event( `VALUE_HELP_FROM` ).
  client->nav_app_call( app = NEW zcl_sample_new_app( )
                        tag = `FROM` ).
```

```abap
IF client->check_on_navigated( ).
  CASE client->get_nav_tag( ).
    WHEN `FROM`.
      " ... take the result for the first field
    WHEN `TO`.
      " ... and for the second
  ENDCASE.
  view_display( ).
ENDIF.
```

`check_nav_pending( )` is true once `main( )` has called `nav_app_call( )` or
`nav_app_leave( )` in this roundtrip. A base class asks it before it prepares a
screen the app is about to give away.

### Messages Across a Navigation

A message toast or box queued in the roundtrip that navigates is dropped.
`keep_messages = abap_true` on `nav_app_leave( )` or `nav_app_call( )` shows it
after the target app has rendered:

```abap
ELSEIF client->check_on_event( `SAVE` ).
  client->message_toast_display( `Saved` ).
  client->nav_app_leave( keep_messages = abap_true ).
```

A carried message box keeps its close event, which the target app receives.

### The Whole Stack in One Class

This app calls further instances of its own class. It shows the stack, the
return and `get_app_prev( )` in one piece — press **Run** and walk down and
back up:

```abap
CLASS zcl_sample_stack DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    DATA mv_note TYPE string.

  PROTECTED SECTION.
    DATA mv_level TYPE i.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_stack IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      " Coming back up: read what the app above left on its own instance
      " (on the first start get_app_prev( ) is this instance, on the way
      " down it is the caller - only on the way up is it a deeper level)
      DATA(lo_prev) = CAST zcl_sample_stack( client->get_app_prev( ) ).
      IF lo_prev->mv_level > mv_level.
        mv_note = |back from level { lo_prev->mv_level }|.
      ENDIF.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` t = |Level { mv_level }|

                  )->tag( `Text`
                      )->a( n = `text` v = client->_bind( mv_note )
                  )->tag( `Button`
                      )->a( n = `text`  v = `call one level deeper`
                      )->a( n = `press` v = client->_event( `DOWN` )
                  )->tag( `Button`
                      )->a( n = `text`    v = `leave, back to the caller`
                      )->a( n = `press`   v = client->_event( `UP` )
                      )->a( n = `enabled` b = client->check_app_prev_stack( ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `DOWN` ).
      DATA(lo_next) = NEW zcl_sample_stack( ).
      lo_next->mv_level = mv_level + 1.
      client->nav_app_call( lo_next ).

    ELSEIF client->check_on_event( `UP` ).
      client->nav_app_leave( ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

`check_app_prev_stack( )` grays out *leave* at the bottom of the stack, where
`nav_app_leave( )` has nothing to return to.

::: tip Browser Back & Forward
By default, the browser's Back button leaves the abap2UI5 page. With
[hash routing](/cookbook/event_navigation/navigation/hash),
`client->follow_up_action( client->cs_event-hash_routing )`, Back and Forward
move between the apps.
:::

A helper class that only has the client reads the running app with
`client->get_app( )`, cast to the app class. For the caller use
`get_app_prev( )`.

## Leaving with Unsaved Changes

Three things can discard what the user typed: leaving the page (close, reload,
a launchpad navigation), the app's own *back*, and the browser's Back button
under [hash routing](/cookbook/event_navigation/navigation/hash). Each needs its
own guard.

The invisible control `z2ui5:Dirty` covers the first. While its `isDirty`
is `true`, the browser asks before the page is closed or reloaded; inside a
Fiori Launchpad on SAPUI5 the launchpad's dirty flag is set instead:

```abap
page->tag( n = `Dirty` ns = `z2ui5`
    )->a( n = `isDirty` v = client->_bind( dirty ) ).
```

The view declares `xmlns:z2ui5="z2ui5.cc"`, and `dirty` is a public
`abap_bool` attribute the app sets when data changes and clears on save.

Typed text reaches ABAP only with the next event. To guard it at once, keep a
copy of the saved record and compare in the browser:

```abap
)->a( n = `isDirty` v = `{= $` && client->_bind( ms_order-note )
                     && ` !== $` && client->_bind( ms_saved-note ) && ` }`
```

The app's own *back* is an event like any other, so the app asks itself:

```abap
WHEN `BACK`.
  IF dirty = abap_true.
    client->message_box_display( text    = `Your changes will be lost. Leave anyway?`
                                 type    = `confirm`
                                 actions = VALUE #( ( `Leave` ) ( `CANCEL` ) )
                                 onclose = `LEAVE_ANSWER` ).
  ELSE.
    client->nav_app_leave( ).
  ENDIF.
WHEN `LEAVE_ANSWER`.
  IF client->get_event_arg( ) = `Leave`.
    client->nav_app_leave( ).
  ENDIF.
```

The browser's Back button under `hash_routing` is covered by neither: the caller
is restored at once, `main( )` of the app being left does not run, and the edits
are gone. An app that has to ask there owns its hash instead, see
[List and Detail in Two Classes](/cookbook/event_navigation/navigation/hash#list-and-detail-in-two-classes).

`Z2UI5_CL_SMP_APP_279` is the complete app.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Call and Leave Apps (nav_app_call) | [`Z2UI5_CL_SMP_APP_024`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_024.clas.abap) |
| Return Data and Events to the Caller | [`Z2UI5_CL_SMP_APP_488`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_488.clas.abap) |
| Data Loss Protection on Leaving (A,C) | [`Z2UI5_CL_SMP_APP_279`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_279.clas.abap) |

<!-- samples:end -->
