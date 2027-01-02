---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_472
  - z2ui5_cl_smp_app_470
  - z2ui5_cl_smp_app_448
  - z2ui5_cl_smp_app_088
  - z2ui5_cl_smp_app_202
  - z2ui5_cl_smp_app_449
  - z2ui5_cl_smp_app_465
  - z2ui5_cl_smp_app_513
  - z2ui5_cl_smp_app_514
  - z2ui5_cl_smp_app_515
  - z2ui5_cl_smp_app_518
description: Frontend actions in abap2UI5 - client->follow_up_action( ) runs a browser-side action without a roundtrip when written into the view, or after the response when called in main( ); the control calls and the view parameter.
---
# Frontend Actions

A frontend action is something the browser does by itself: close a popup, set
the focus, copy a text, open a tab. The app asks for it with
`client->follow_up_action( )`. Where you write the call decides when the
browser runs it:

| Where you write it | When the browser runs it | Roundtrip |
|---|---|---|
| in a view attribute, e.g. as the value of `press` | when the user clicks | none: `main` is not called |
| as a statement in `main` | after the response of this roundtrip has arrived | the one that is already running |

`client->_event( )`, in contrast, sends the click to the backend and runs
`main`: see [Handling Events in ABAP](/cookbook/event_navigation/backend).

![Three timelines: _event( ) sends the click to main( ) and gets a response; follow_up_action( ) in a view attribute runs in the browser only, with no roundtrip; follow_up_action( ) as a statement in main( ) runs in the browser after the response](/cookbook/event_navigation/frontend-action.svg)

## The two positions

The call is the same in both positions: same `val`, same `t_arg`, same `view`.

**In a view attribute**, the result of the call is the value of the
attribute, and the browser runs the action when the user clicks:

```abap
)->tag( `Button`
    )->a( n = `text`  v = `close`
    )->a( n = `press` v = client->follow_up_action( client->cs_event-popup_close ) )
```

An action without arguments needs no `t_arg`, and `val` no name.

**As a statement** in `main`, the browser runs the action once the response
arrives, so *after* your backend work is done:

```abap
IF client->check_on_event( `SAVE` ).
  save( ).
  client->message_toast_display( `saved` ).
  client->follow_up_action(               " runs in the browser after this response
      val   = client->cs_event-set_title
      t_arg = VALUE #( ( |Invoice { mv_id }| ) ) ).
ENDIF.
```

Every action in the list below works in both positions, with five
exceptions: `hash_routing`, `hash_set`, `hash_replace`, `hash_attach_changed`
and `app_state_set_active` are options of the backend's response and work
only as a statement.

## The Frontend Actions {#the-frontend-events}

Every frontend action is a constant of `z2ui5_if_client=>cs_event`. The
generated [client API reference](/resources/api) lists all of them with their
arguments. The families:

| Family | Constants |
| --- | --- |
| close a popup or popover | the two `*_close` events |
| browser | `clipboard_copy`, `set_title`, `set_favicon`, `open_new_tab`, `download_b64_file`, `system_logout`, `set_content_density`, … |
| view | `set_focus`, `scroll_to`, `scroll_into_view`, `set_size_limit`, `set_odata_model` |
| control calls | `control_by_id`, `control_global`, `binding_call`, `bind_element` |
| launchpad | `cross_app_nav_to_ext`, `cross_app_nav_to_prev_app`, `cross_app_nav_get_links`, `set_title_launchpad`, `set_app_full_width` |
| URL | the `hash_*` and `app_state_*` family |
| other | `start_timer`, `stop_timer`, `keyboard_shortcut`, `store_data`, `play_audio`, `urlhelper`, the smart-control handshakes |

`start_timer` raises a backend event after a delay. Its `t_arg`:

1. the event name
2. the delay in milliseconds
3. optional: `X` keeps the busy indicator down for that tick
4. optional: `X` repeats the timer until `stop_timer` ends it

For a poll, `client->timer_set( )` is simpler: the framework keeps that timer
running while the app has the screen - see
[Timer](/cookbook/browser_interaction/timer).

`set_content_density` sets the size UI5 gives every control of the page:
`compact`, the default, for mouse and keyboard, or `cozy` (buttons and fields
2.75rem high) for touch devices such as a scanner or a tablet:

```abap
client->follow_up_action( val   = client->cs_event-set_content_density
                          t_arg = VALUE #( ( `cozy` ) ) ).
```

The density stays with the page until an app sets another one. An embedded
app whose host keeps the page changes nothing, and any other value is logged
and ignored. Available from 1.153.0.

Some of these actions have their own pages:

- [`keyboard_shortcut`](/cookbook/browser_interaction/keyboard_shortcuts)
  binds key combinations to backend events
- [the `hash_*` family](/cookbook/event_navigation/navigation/hash) lets the
  router or the app itself control the URL fragment
- [`smart_variant_init` / `filter_bar_variant_init`](/cookbook/expert_more/smart_controls)
  set up variant management for smart controls

The pages under [Browser Interaction](/cookbook/browser_interaction/title) and
[Device Capabilities](/cookbook/device_capabilities/upload_download) carry the
argument list of each action.

Example: open a new tab from a button press, without a roundtrip:
```abap
METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->tag( `Button`
                      )->a( n = `text`  v = `open new tab`
                      )->a( n = `press` v = client->follow_up_action(
                                               val   = client->cs_event-open_new_tab
                                               t_arg = VALUE #( ( `/sap/bc/z2ui5?app_start=zcl_my_report` ) ) ) ).

      client->view_display( view->stringify( ) ).

    ENDIF.

ENDMETHOD.
```

The URL has to be on the app's own origin; the frontend refuses any other
with an error message. The same holds for `location_reload`, which navigates
the current tab to the URL in its one argument. For an external site, use
`urlhelper` with `REDIRECT` and a JSON argument. It accepts any `http` or
`https` address:

```abap
client->follow_up_action(
    val   = client->cs_event-urlhelper
    t_arg = VALUE #( ( `REDIRECT` )
                     ( `{"URL":"https://github.com/abap2UI5","NEW_WINDOW":true}` ) ) ).
```

## Calling control methods on the frontend

Four constants call a control, a global object, a binding or a whole view slot.
Their arguments are **positional**: an empty argument between two filled ones
keeps its place as ``` `` ```.

| Event            | `t_arg` (positional)                                                                 |
| ---------------- | ------------------------------------------------------------------------------------ |
| `control_by_id`  | `id`, `method`, `params…` — call a method on a control resolved by id                 |
| `control_global` | `object`, `method`, `params…` — `MESSAGE_TOAST`, `MESSAGE_BOX`, `BUSY_INDICATOR`, `THEMING`, `POPUP`, `INVISIBLE_MESSAGE`, `FORMATTING`, `ICON_POOL` |
| `binding_call`   | `id`, `aggregation`, `method`, `params…` — e.g. `filter` (path, operator, value1, value2) or `sort` (path, descending, group) on the aggregation's binding |
| `bind_element`   | `index`, `_bind( table )` — element-bind a whole view slot to a table row, see below  |

`control_by_id` calls any public control method that is not on the framework's
**denylist**: destroying views, re-rendering and detaching the framework's
handlers are blocked. A blocked method, an unknown id or a method the control
does not have is logged in the browser console; the user sees nothing.

A control inside a bound aggregation has a generated id. Address it by
position, as `<control id>/<aggregation>/<index>`, 0-based: `carousel/pages/2`
is the third page.

`control_global` and `binding_call` are strict allow lists: only the listed
global objects and the binding methods `filter` / `sort` can be called. Four
of those objects need a newer UI5 release; on an older one the call is logged
and does nothing:

- `POPUP-setWithinArea` confines every popup to one control instead of to the
  window (UI5 &ge; 1.89; an empty argument releases it again)
- `INVISIBLE_MESSAGE-announce` reads a text out to a screen reader without
  rendering it (UI5 &ge; 1.78; `t_arg` = text, mode)
- `FORMATTING-setCustomCurrencies` / `-addCustomCurrencies` register currency
  codes the standard `sap.ui.model.type.Currency` does not know (UI5 &ge;
  1.120). `set…` REPLACES the whole registration, `add…` MERGES codes into
  it.
- `THEMING-setTheme` switches the theme (UI5 &ge; 1.118)

```abap
" toggle a MessagePopover open, anchored to the pressing button, no roundtrip
)->a( n = `press` v = client->follow_up_action(
                        val   = client->cs_event-control_by_id
                        t_arg = VALUE #( ( `msgPopover` ) ( `toggleBy` ) ( `${$source>/id}` ) ) ) )
```

A `t_arg` argument that starts with a brace travels as **real JSON**. That is
how `MESSAGE_TOAST` and `MESSAGE_BOX` take their UI5 options: the last argument
is the option object of `sap.m.MessageToast.show( )` or
`sap.m.MessageBox.<type>( )`, with the box type as the method:

```abap
client->follow_up_action(
    val   = client->cs_event-control_global
    t_arg = VALUE #( ( `MESSAGE_BOX` ) ( `error` ) ( `Not saved.` )
                     ( `{"contentWidth":"30rem","icon":"WARNING"}` ) ) ).
```

Which options belong here and which on `client->message_box_display( )`, see
[Message](/cookbook/translation_messages/message).

A control call as a **statement** in `main`, run after the response:

```abap
" after backend processing, pick the branch of a wizard: setNextStep is the
" STEP's method, so the current step is the control addressed
client->follow_up_action(
    val   = client->cs_event-control_by_id
    t_arg = VALUE #( ( `STEP1` ) ( `setNextStep` ) ( `STEP2` ) ) ).
```


### How the arguments are read

An argument of `control_by_id` is text. `X` and `true` become `true`, a blank
and `false` become `false`; a string property takes the text as it is. For
these methods the frontend converts the argument:

| Methods | Argument |
|---|---|
| `to`, `backToPage`, `toDetail`, `toMaster`, `setActivePage` | the id of the page |
| `goToStep`, `setNextStep`, `setCurrentStep`, `discardProgress` of a `Wizard` and its steps | the id of the step |
| `openBy`, `toggleBy` | the id of the control to open next to |
| `setSelectedItem`, `setSelectedSection` | the id of the item or section; empty clears the selection |
| `setSticky`, `setHiddenInPopin`, `setP13nData` | a JSON array, e.g. `["ColumnHeaders"]` |

Four methods are the frontend's own, because UI5 has none an app could call
with text:

| Method | What it does |
|---|---|
| `css` | sets one CSS property of the control: `width`, `height` and their `min-` / `max-` forms, `color`, `background-color`, `font-size` or `opacity`. An empty value removes it, and the next rendering of the control loses it |
| `expandSelected`, `collapseSelected` | opens or closes the selected nodes of a `Tree` or `TreeTable` |
| `setAsyncURLHandler` | which links in the texts of a `MessagePopover` can be clicked: `ALLOW_ALL`, `RELATIVE_ONLY` or `DENY_ALL` |

```abap
" select the second row of the table with the id `tab`
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `tab` ) ( `setSelectedItem` ) ( `tab/items/1` ) ) ).
```

When the control has a property for it, bind that instead (`sticky`,
`hiddenInPopin`): a bound value survives the next `view_display( )`.

### Icons of another font

UI5 knows the font `SAP-icons` by itself. An icon of another collection, such
as `sap-icon://SAP-icons-TNT/application-service`, stays empty until its font
is registered, and only the browser console says so. Pass the name of the
collection and the folder of its font:

```abap
client->follow_up_action( val   = client->cs_event-control_global
                          t_arg = VALUE #( ( `ICON_POOL` )
                                           ( `registerFont` )
                                           ( `SAP-icons-TNT` )
                                           ( `sap/tnt/themes/base/fonts/` ) ) ).
```

Once per page is enough. The call runs after the view of the same response has
rendered, so show the first icon with a later `view_display( )`:
`Z2UI5_CL_SMP_APP_518` starts a timer of 0 ms for it.

### Element-binding a view slot: `bind_element`

`bind_element` binds a whole view slot (popup, popover, main, …) to one row of a
bound table, like `oControl.bindElement( )` in UI5. All *relative* bindings in
that slot (`{NAME}`, `{CATEGORY}`, nested aggregations) then resolve against
that row, so a detail popup needs no copy of the data:

```abap
client->popup_display( popup->stringify( ) ).

" element-bind the popup slot to one row of t_product - the index is 0-based
client->follow_up_action(
    val   = client->cs_event-bind_element
    view  = client->cs_view-popup
    t_arg = VALUE #( ( |{ lv_tabix - 1 }| ) ( client->_bind( t_product ) ) ) ).
```

An index that is no such number is logged, and the slot keeps its binding.
Sample `Z2UI5_CL_SMP_APP_470` is the complete example; it reads the 0-based
index off the pressed row.

### The `view` parameter

The `view` parameter of `follow_up_action( )` says where `control_by_id` looks
for the id:

- `cs_view-main`, the default: in all open views
- `cs_view-popup`, `cs_view-popover`, `cs_view-nested`, `cs_view-nested2`: in
  that view first, then in all open views

```abap
" call a method on a control that lives inside the popup view
)->a( n = `select` v = client->follow_up_action(
                         val   = client->cs_event-control_by_id
                         view  = client->cs_view-popup
                         t_arg = VALUE #( ( `NavCon` ) ( `to` ) ( `${$parameters>/selectedKey}` ) ) ) )
```

Do not write the slot into `t_arg`: a `` `MAIN` `` there shifts every argument
by one and the call fails on the frontend; see
[Deprecations](/resources/deprecations#the-view-slot-of-a-control-call).

`control_global` ignores `view`, and `binding_call` always looks in all open
views. For `bind_element`, `view` is the slot to bind.

## Raw JavaScript

The backend cannot send JavaScript to the browser. A `val` that is not one of
the `cs_event` names is not run, only logged in the browser console. Use
instead:

- `control_global` for the UI5 globals (`MessageToast`, `MessageBox`,
  `BusyIndicator`, …)
- `control_by_id` for a control method
- `hash_back` for `history.back( )`
- a [Custom Control](/advanced/extensibility/custom_control) in the customer
  frontend BSP for frontend code of your own

The removed form is on
[Deprecations](/resources/deprecations#the-z2ui5-frontend-global).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Link with preventDefault | [`Z2UI5_CL_SMP_APP_472`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_472.clas.abap) |
| Element Binding to the Selected Row (A) | [`Z2UI5_CL_SMP_APP_470`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_470.clas.abap) |
| Expand a Panel by ID (setExpanded) (A) | [`Z2UI5_CL_SMP_APP_448`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_448.clas.abap) |
| Switch NavContainer Page by ID (A) | [`Z2UI5_CL_SMP_APP_088`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_088.clas.abap) |
| Wizard with Steps (A) | [`Z2UI5_CL_SMP_APP_202`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_202.clas.abap) |
| Open the PDF Viewer by ID (A) | [`Z2UI5_CL_SMP_APP_449`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_449.clas.abap) |
| Toggle by ID (toggleBy) (A) | [`Z2UI5_CL_SMP_APP_465`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_465.clas.abap) |
| Inline CSS on a Control (css) (A) | [`Z2UI5_CL_SMP_APP_513`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_513.clas.abap) |
| Aggregation Item by Index (A) | [`Z2UI5_CL_SMP_APP_514`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_514.clas.abap) |
| The Global Busy Indicator (A) | [`Z2UI5_CL_SMP_APP_515`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_515.clas.abap) |
| Register an Icon Font (A) | [`Z2UI5_CL_SMP_APP_518`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_518.clas.abap) |

<!-- samples:end -->
