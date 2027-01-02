---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_167
  - z2ui5_cl_smp_app_197
description: Backend events in abap2UI5 - client->_event( ) attaches an event name to a control and main( ) handles it, with arguments from the source control, the event parameters or the model, and the options per event in s_ctrl.
---
# Handling Events in ABAP

An event is what the user did: a button press, a row click, a changed field.
`client->_event( )` attaches an event name to a control, and
`client->check_on_event( )` asks for that name in `main`. Each event is one
roundtrip. For an action that needs no backend, see
[Frontend Actions](/cookbook/event_navigation/frontend).

## Basic

Assign the result of `client->_event( )` to the event property of the control,
here the `press` of a button. When the user presses it, `main` runs the branch
with the same name:

```abap
METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->tag( `Button`
                      )->a( n = `text`  v = `post`
                      )->a( n = `press` v = client->_event( `BUTTON_POST` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `BUTTON_POST` ).
      client->message_box_display( `The button was pressed` ).

    ENDIF.

ENDMETHOD.
```

## Sending a Value with the Event {#source}

The parameter `arg` sends one value with the event, and
`client->get_event_arg( )` reads it in the handler. Two lines of the example
above change:

```abap
)->a( n = `press` v = client->_event(
                        val = `BUTTON_POST`
                        arg = `${$source>/text}` ) ).   " the text of the button
```

```abap
ELSEIF client->check_on_event( `BUTTON_POST` ).
  client->message_box_display( |The button text is { client->get_event_arg( ) }| ).
```

What `arg` contains decides where the value comes from:

| You write in `arg` | The handler receives | Example result |
|---|---|---|
| `${$source>/text}` | a property of the control that fired the event | `post` |
| `${$parameters>/id}` | a parameter of the UI5 event | `__component0---mainView--button_id` |
| `$event>sId` | an attribute of the UI5 event object | `press` |
| `${PRODUCT}` | a field of the table row the control stands in | the `PRODUCT` of that row |
| `` `$` && client->_bind( name ) `` | the current value of a bound attribute — see [Model Properties](#model-properties) | what the user typed |

### Parameters

`${$parameters>/id}` reads the parameter `id` of the event. The UI5 API
reference lists the parameters of every event.

The `id` of a control arrives with a prefix in front, for example
`__component0---mainView--button_id`. The prefix is not stable: `mainView` and
`mainView2` alternate when the main view is replaced. Compare only the part
behind the last `--`.

### Event

`$event>sId` reads the attribute `sId` of the UI5 event object, the name of
the event (`press`). `$event` has no `${...}` around it and no leading `/`.

::: warning
Use only public, released attributes of the event object. Others can change
with the next UI5 version.
:::

For details, see the
[UI5 docs on event handler arguments](https://sdk.openui5.org/#/topic/b0fb4de7364f4bcbb053a99aa645affe)
and sample `Z2UI5_CL_SMP_APP_167`.

## Enter in an Input

`submit` is the event an `Input` fires when the user presses Enter. The typed
value is already in the bound attribute when the handler runs:

```abap
)->tag( `Input`
    )->a( n = `value`  v = client->_bind( mv_search )
    )->a( n = `submit` v = client->_event( `SEARCH` ) )
```

`change` also fires when the user leaves the field, `liveChange` on every
keystroke. For Enter or another key anywhere on the page, register a
[keyboard shortcut](/cookbook/browser_interaction/keyboard_shortcuts).

::: warning `change` and a button on the same screen
A user who types and then clicks *Save* fires two events: `change` when the
field loses the focus, then `press`. The `press` meets the running roundtrip and
is dropped, so the first click does nothing. Either leave `change` out and check
the values in the `SAVE` branch, where the typed values have already arrived, or
keep the click with `check_queue_last`:

```abap
)->a( n = `press` v = client->_event( val    = `SAVE`
                                      s_ctrl = VALUE #( check_queue_last = abap_true ) )
```
:::

## More Than One Argument

`t_arg` sends two or more values as a table; `arg = x` is short for
``t_arg = VALUE #( ( x ) )``. In the handler, `get_event_arg( n )` reads the
value at position `n`, the first one by default. A position that does not exist
returns an empty string. The whole list is in `client->get( )-t_event_arg`:

```abap
)->a( n = `press` v = client->_event(
                        val   = `ROW_PRESS`
                        t_arg = VALUE #( ( `${$source>/title}` )
                                         ( `${$parameters>/id}` )
                                         ( `$event>sId` ) ) ) )
```

```abap
IF client->check_on_event( `ROW_PRESS` ).
    DATA(lv_title) = client->get_event_arg( ).
    DATA(lv_id)    = client->get_event_arg( 2 ).
    DATA(lv_type)  = client->get_event_arg( 3 ).
ENDIF.
```

An argument that starts with `$` or `{` is written into the view **raw**, as a
live UI5 expression. So plain data that starts with one of those characters - a
text a user typed, a key from a foreign system - is *evaluated*, not passed. An
event that sends data, not bindings, sets `s_ctrl-check_arg_literal`; see the
next section.

## Options per Event: `s_ctrl` {#the-per-wire-options-s-ctrl}

The parameter `s_ctrl` of `_event( )` is a structure of options for this one
event binding. They are fixed when the view is built:

| Option | What it decides |
|---|---|
| `check_queue_last` | The **last** event this event binding fires while a roundtrip runs is kept and sent after the response, instead of being dropped. For an event that fires on every keystroke — `liveChange`, `liveSearch`, `sliderChange` — so the backend ends on the control's current value |
| `check_no_busy` | Keeps the full-screen busy indicator down for this event. For an event on every keystroke, where the overlay flashes over the field. Pair it with `check_queue_last`: an event fired during a roundtrip is still dropped without it |
| `check_prevent_default` | Cancels the control's built-in default for this event (`oEvent.preventDefault( )`) — a `sap.tnt` `NavigationListItem` press that must not select the item, a `Link` that must not follow its `href`. The event is still sent |
| `prevent_default_expr` | The same, decided **each time the event fires**: a client expression that cancels the default only when it is truthy, e.g. `${$parameters>/column}.getId().indexOf('COL_DATE') >= 0` for one column. Wins over `check_prevent_default` when both are set |
| `check_arg_literal` | Quotes **every** argument of this event as a string, for an event whose arguments are data, not bindings — see [More Than One Argument](#more-than-one-argument) |
| `debounce_ms` | Waits this many milliseconds after the last firing and sends only that one, so a burst of keystrokes is one roundtrip. Includes `check_queue_last`. `0`, the default, sends at once. On `main`, in the release after 1.153.0 |

A live search needs two of them:

```abap
)->tag( `SearchField`
    )->a( n = `value`      v = client->_bind( mv_search )
    )->a( n = `liveChange` v = client->_event(
                                 val    = `SEARCH`
                                 s_ctrl = VALUE #( check_queue_last = abap_true
                                                   check_no_busy    = abap_true ) ) )
```

Sample `Z2UI5_CL_SMP_APP_059` on [Tables](/cookbook/model/tables) is the
complete live search.

### The Busy Indicator

The framework shows the busy indicator, a spinner, when a roundtrip takes longer
than a second, or at once when the user clicks again while one is running. An
app needs no code for it.

For a wait that spans several roundtrips, such as polling a job with a
[timer](/cookbook/browser_interaction/timer), the app shows it itself:

```abap
client->follow_up_action( val   = client->cs_event-control_global
                          t_arg = VALUE #( ( `BUSY_INDICATOR` ) ( `show` ) ( `0` ) ) ).

client->follow_up_action( val   = client->cs_event-control_global
                          t_arg = VALUE #( ( `BUSY_INDICATOR` ) ( `hide` ) ) ).
```

It blocks the whole screen. The framework takes it down at the end of every
roundtrip, so send `show` again in every response while the wait goes on.

## A Control in Another View Slot

`$controller.slotValue( slot, id, getter )` reads what a **different** control
currently holds, in the same or in another view slot. Use it for a value that
is not bound, for example an image editor in a dialog:

```abap
)->a( n = `press` v = client->_event(
                        val = `SAVE`
                        arg = `$controller.slotValue('POPUP','myEditor','getImagePngDataURL')` ) ).
```

```abap
IF client->check_on_event( `SAVE` ).
    DATA(image) = client->get_event_arg( ).
    client->popup_destroy( ).
ENDIF.
```

The slot is one of the `cs_view` values — `MAIN`, `NEST`, `NEST2`, `POPUP`,
`POPOVER`. An **empty** slot searches every open one and then the global
registry.

The getter takes no arguments, and its name starts with `get`, `is` or `has`;
no other method is called. To *call* a control, use
[`cs_event-control_by_id`](/cookbook/event_navigation/frontend#calling-control-methods-on-the-frontend).

::: tip It never throws, it logs
A closed view, an unknown id, a method that is missing or no getter, a getter
that throws: each case is written to the browser console and sent as the empty
string, and the event still reaches the backend.
:::

`$controller.slotById( slot, id )` returns the control itself, or `null` when
it is not found. Use it as the argument of `$controller.textPath( )`: a method
call on `null` throws, and the whole event is lost.

`$controller.textPath( control )` returns the titles and labels on the way up
from a control, so a handler can tell which panel or tab a press came from:
``arg = `$controller.textPath( ${$parameters>/item} )` ``.

## Model Properties
Send the current value of a bound attribute with the event. `_bind( )` returns
the binding path in braces, and the `$` in front turns it into an argument:
```abap
CLASS zcl_sample_event_model DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA name TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_event_model IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->tag( `Input`
                      )->a( n = `value` v = client->_bind( name )
                  )->tag( `Button`
                      )->a( n = `text`  v = `post`
                      )->a( n = `press` v = client->_event(
                                            val = `BUTTON_POST`
                                            arg = `$` && client->_bind( name ) ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `BUTTON_POST` ).
      client->message_box_display( |The name is { client->get_event_arg( ) }| ).

    ENDIF.

ENDMETHOD.

ENDCLASS.
```

::: tip
Demo only. In a handler, read `name` directly: the framework has already
updated it.
:::

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Extra Arguments with t_arg | [`Z2UI5_CL_SMP_APP_167`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_167.clas.abap) |
| Control Objects in t_arg (FacetFilter) | [`Z2UI5_CL_SMP_APP_197`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_197.clas.abap) |

<!-- samples:end -->
