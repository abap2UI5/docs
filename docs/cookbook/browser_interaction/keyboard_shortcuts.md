---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_471
description: Bind a key combination to a named backend event with the keyboard_shortcut frontend action - spelling, aliases, scoped registrations for a popup, and how to remove one.
---
# Keyboard Shortcuts

The `keyboard_shortcut` frontend action binds a key combination to a **named backend event**. Pressing it fires the event like a button press, and the browser default for the combination is suppressed.

## Registering a Shortcut

`t_arg` is the key combination and the backend event name. Register in the `check_on_navigated( )` branch, so the shortcuts are back when a called app returns:

```abap
CLASS zcl_sample_shortcut DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_shortcut IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      client->follow_up_action( val   = client->cs_event-keyboard_shortcut
                                t_arg = VALUE #( ( `Ctrl+S` )
                                                 ( `SAVE` ) ) ).

      client->follow_up_action( val   = client->cs_event-keyboard_shortcut
                                t_arg = VALUE #( ( `Ctrl+D` )
                                                 ( `DELETE` ) ) ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Keyboard Shortcuts`

                  )->tag( `Text`
                      )->a( n = `text` v = `Press Ctrl+S or Ctrl+D` ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `SAVE` ).
      client->message_toast_display( `Saved via Ctrl+S` ).

    ELSEIF client->check_on_event( `DELETE` ).
      client->message_toast_display( `Deleted via Ctrl+D` ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Behavior

- **Spelling** follows the UI5 convention: `Ctrl+S`, `Ctrl+Shift+D`, `F2`. Common aliases are normalized (`Cmd`/`Command` → `Meta`, `Control` → `Ctrl`, `Esc` → `Escape`, `Return` → `Enter`, …), so registration and keypress match for any spelling. The `+` key itself is spelled with the separator as the key: `Ctrl++`.
- **A character the layout only produces with Shift** arrives with Shift held. Examples are `+` and `?` on a US keyboard and the digits on AZERTY. A registration without `Shift` therefore matches it as well. `Ctrl+Shift+S` and `Ctrl+S` stay apart, because for a letter Shift decides the case.
- **The focused field is committed first.** A shortcut pressed while typing in an input comes before the field's `change`. The frontend therefore commits the field the way leaving it would, and the backend sees the typed value.
- **One registration per combination and scope.** Registering the same combination again rebinds it — no need to unregister first.
- **Unregister** a combination by sending it with an empty event name:

```abap
client->follow_up_action( val   = client->cs_event-keyboard_shortcut
                          t_arg = VALUE #( ( `Ctrl+S` )
                                           ( `` ) ) ).
```

- **Lifetime:** the registry lives in the frontend and survives every roundtrip until the app is left. Navigating to another app starts from an empty set.

The same registration works without a backend roundtrip: write the `follow_up_action( )` call as a view attribute, with the identical `t_arg` — see [the two positions](/cookbook/event_navigation/frontend#the-two-positions).

## Scoped Shortcuts

An optional third argument limits the registration to a scope, so the same key does something else while a popup is open. The scope is one of two things:

- a view slot, a value of `client->cs_view`: the popup, the popover, a nested view or the main view
- the id of a control declared in the view that can be open or closed, such as a `Dialog` in `dependents` opened with `control_by_id`

A control scope wins over a slot scope, the innermost open slot wins over an outer one, and the registration without a scope applies when no scope is open:

```abap
" page level: Ctrl+S saves the record
client->follow_up_action( val   = client->cs_event-keyboard_shortcut
                          t_arg = VALUE #( ( `Ctrl+S` ) ( `SAVE` ) ) ).

" while the popup is open: the same key saves the popup instead
client->follow_up_action( val   = client->cs_event-keyboard_shortcut
                          t_arg = VALUE #( ( `Ctrl+S` ) ( `POPUP_SAVE` ) ( client->cs_view-popup ) ) ).
```

A slot-scoped shortcut is dispatched through that slot's own controller, so what the user typed into the dialog travels with the event, as the dialog's own Save button would send it. An empty event name removes the registration of that scope only — `( `Ctrl+S` ) ( `` ) ( client->cs_view-popup )` leaves the page-level `SAVE` in place.

For controlling the *soft keyboard* on mobile devices, see [Soft Keyboard](/cookbook/browser_interaction/soft_keyboard).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Keyboard Shortcuts, Ctrl+S (A) | [`Z2UI5_CL_SMP_APP_471`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_471.clas.abap) |

<!-- samples:end -->
