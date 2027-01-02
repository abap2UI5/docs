---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_064
  - z2ui5_cl_smp_app_028
description: Raise a backend event on a timer - timer_set( ) declares a repeating timer the framework keeps running while the app has the screen; the start_timer frontend action fires once or repeats, with an optional flag that keeps the busy indicator down.
---
# Timer

Raise a backend event after a delay, or every few seconds, without user interaction. There are two ways:

- `client->timer_set( )` **declares** a repeating timer for the app. The framework keeps it running for as long as the app has the screen.
- The `start_timer` frontend action fires **once** after a delay, or repeats when asked to.

Each tick is an event like any other, handled with `check_on_event( )`.

## Periodic Refresh

Declare the timer once, with the event of every tick and the delay in milliseconds:

```abap
CLASS zcl_sample_timer DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA counter TYPE i.

  PROTECTED SECTION.
    DATA client TYPE REF TO z2ui5_if_client.

    METHODS view_display.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_timer IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    me->client = client.
    IF client->check_on_init( ).
      view_display( ).
      client->timer_set( event = `TICK` delay_ms = 2000 ).
    ELSEIF client->check_on_navigated( ).
      view_display( ).
    ELSEIF client->check_on_event( `TICK` ).
      counter = counter + 1.
    ENDIF.

  ENDMETHOD.

  METHOD view_display.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

            )->ele( `Page`
                )->a( n = `title` v = `abap2UI5 - Timer`

                )->tag( `Text`
                    )->a( n = `text` v = client->_bind( counter ) ).

    client->view_display( view->stringify( ) ).

  ENDMETHOD.
ENDCLASS.
```

The counter increments every 2 seconds. The declaration is stored with the app. The timer stops when the app is left with `nav_app_call( )` or `nav_app_leave( )` and runs again when the app gets the screen back: after a called app or popup app, a browser Back/Forward restore or an app-state link. The `check_on_navigated( )` branch has nothing to do for it.

- **Stop it** with `client->timer_stop( )`. An empty event or a delay of 0 does the same.
- **Change it** by calling `timer_set( )` with other values; the new timer runs from this response on.
- **Calling it again** with the same values is harmless, for example from the method that renders the view: a running timer is not sent again.

A user event between two ticks pauses the timer: the next tick comes the full delay after that event's response. A click during a tick is sent once the tick's response is applied.

## One-Shot Timer

The `start_timer` frontend action fires once. Pass the event name and the delay in milliseconds:

```abap
ELSEIF client->check_on_event( `BUTTON_OPEN_NEW_TAB` ).
  client->follow_up_action( val   = client->cs_event-start_timer
                  t_arg = VALUE #( ( `FIRE_OPEN_TAB` ) ( `500` ) ) ).

ELSEIF client->check_on_event( `FIRE_OPEN_TAB` ).
  client->follow_up_action( val   = client->cs_event-open_new_tab
                  t_arg = VALUE #( ( `/sap/bc/z2ui5?app_start=z2ui5_cl_my_report` ) ) ).
```

- **Every roundtrip cancels a pending one-shot timer.** After a user event within the delay, the handler has to call `start_timer` again.
- **There is one timer per app.** A second `start_timer` replaces the first. Called from a handler, `start_timer` or `stop_timer` also drops a `timer_set( )` declaration; call `timer_set( )` again to restore it.

## Repeating Without a Declaration

Prefer `timer_set( )` for a poll: it also comes back after a navigation. `start_timer` repeats with a fourth argument `` `X` `` - the arguments are event, delay, no-busy flag and repeat flag. It keeps running under a popup of the same app and ends with `cs_event-stop_timer`, a new `start_timer`, a navigation to another app or a Back/Forward restore:

```abap
client->follow_up_action( val   = client->cs_event-start_timer
                          t_arg = VALUE #( ( `TICK` ) ( `5000` ) ( `` ) ( `X` ) ) ).
```

`cs_event-stop_timer` cancels the pending tick and ends a repeating timer. Written into the `press` of a button, it does so without a roundtrip. A timer declared with `timer_set( )` then starts again when the app gets the screen back.

## Without the Busy Indicator

When a tick takes longer than a second, the full-screen busy indicator comes up. For a tick nobody is waiting for, such as a background poll, keep it down with `no_busy`:

```abap
client->timer_set( event    = `TICK`
                   delay_ms = 5000
                   no_busy  = abap_true ).
```

With `start_timer` it is the third argument, `` `X` ``:

```abap
client->follow_up_action( val   = client->cs_event-start_timer
                          t_arg = VALUE #( ( `TICK` ) ( `5000` ) ( `X` ) ) ).
```

Write the string `` `X` ``, not `abap_true`: `t_arg` is a string table, and abaplint rejects a `c` value as its row. For an `_event( )` the same flag is [`check_no_busy`](/resources/api#event).

::: warning
Each tick is a full backend roundtrip. Use intervals of 2000 ms or more to keep the server load low. A tick that changes nothing in the app writes no new draft.
:::

## While the User Is Typing

A tick that only changes data leaves the focus and the typed text where they are. Do not call `view_display( )` in its branch: it builds new controls.

A `SearchField` writes every keystroke into its bound attribute, so a tick can arrive with half a word. If the tick filters too, keep the applied filter in an attribute of its own:

```abap
ELSEIF client->check_on_event( `SEARCH` ).
  mv_filter = mv_search.
  filter_rows( ).

ELSEIF client->check_on_event( `TICK` ).
  read_jobs( ).
  filter_rows( ).   " uses mv_filter, not mv_search
```

## Showing Progress of a Long Step

The browser shows nothing new until `main( )` returns, so a progress bar changed
inside a loop jumps straight to its last value. Split the work into packages, one
per roundtrip, and let a one-shot timer start the next:

```abap
ELSEIF client->check_on_event( `STEP` ).

  process_next_package( ).
  mv_percent = mv_percent + 25.
  IF mv_percent < 100.
    client->follow_up_action( val   = client->cs_event-start_timer
                              t_arg = VALUE #( ( `STEP` ) ( `0` ) ( `X` ) ) ).
  ENDIF.
```

Bind `mv_percent` to `percentValue` of a `ProgressIndicator`; the third argument
keeps the busy indicator away. Each package is a roundtrip and an LUW of its own.
Work that must be one LUW, or that has to go on after the user closes the page,
belongs in a background job. Sample `Z2UI5_CL_SMP_APP_064` is the complete app.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Progress Indicator during a Backend Call (A) | [`Z2UI5_CL_SMP_APP_064`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_064.clas.abap) |
| Refresh the View Every n Seconds (A) | [`Z2UI5_CL_SMP_APP_028`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_028.clas.abap) |

<!-- samples:end -->
