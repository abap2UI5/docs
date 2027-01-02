---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_065
  - z2ui5_cl_smp_app_104
  - z2ui5_cl_smp_app_097
  - z2ui5_cl_smp_app_098
  - z2ui5_cl_smp_app_176
description: Nested views in abap2UI5 - nest_view_display( ) renders a second view into a control of the main view, so one part of the screen is re-rendered on its own. With the parameters and a master-detail example.
---
# Nested Views

A **nested view** is a separate XML view rendered into a *placeholder* control of another view. The main view stays on screen; only the nested view is rendered and re-rendered. Use it for master-detail screens, side panels, tab content and any part of the UI that updates without rebuilding the page.

The goal is the same as with SAPUI5's [nested views](https://sapui5.hana.ondemand.com/sdk/#/topic/df8c9c3d6f2a4d728ba7d6f4cb6c6d35) (`<mvc:XMLView viewName="..."/>`), but the wiring is done from ABAP at runtime: no static view file is referenced. The app builds the nested view's XML and names the control of the main view it goes into.

## The Basic Pattern

Two parts:

1. **An anchor in the main view** — any control with an `id`. The nested view is inserted *into* this control.
2. **A nested view + a `nest_view_display` call** — sends the view to the named anchor.

```abap
CLASS zcl_sample_nest DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    DATA mv_input_nest TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_nest IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      " 1) Main view with an anchor
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->a( n = `title` v = `Main View`
                      )->a( n = `id`    v = `test`        " <-- the anchor id

                      )->ele( `content`
                          )->tag( `Button`
                              )->a( n = `text`  v = `Re-render only the nested view`
                              )->a( n = `press` v = client->_event( `NEST` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `NEST` ).

      " 2) Nested view, built like any other view
      DATA(nested) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Nested View`

                  )->tag( `Input`
                      )->a( n = `value` v = client->_bind( mv_input_nest )
                  )->tag( `Button`
                      )->a( n = `text`  v = `event`
                      )->a( n = `press` v = client->_event( `TEST` ) ).

      client->nest_view_display(
          val            = nested->stringify( )
          id             = `test`                " target the anchor
          method_insert  = `addContent`          " UI5 mutator on that control
          method_destroy = `removeAllContent` ). " and the one that clears it first

    ELSEIF client->check_on_event( `TEST` ).
      client->message_toast_display( |nested input: { mv_input_nest }| ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

`view_display` renders the main view with the page `id="test"`. On the button press, `nest_view_display` sends the nested XML to the client, which calls `removeAllContent( )` and then `addContent( ... )` on the control with that id. The nested view appears inside the page; the page itself is not re-rendered.

The *event* button shows the nested input's value in a toast: both views share one model.

The full pattern (re-render everything vs. main only vs. nested only) is in `Z2UI5_CL_SMP_APP_065`.

## `nest_view_display` Parameters

| Parameter        | Meaning                                                                                            |
| ---------------- | -------------------------------------------------------------------------------------------------- |
| `val`            | The nested view's XML, produced by `stringify( )`.                                                 |
| `id`             | The id of the anchor control in the main view.                                                     |
| `method_insert`  | UI5 mutator method called on the anchor to add the nested view (e.g. `addContent`).                |
| `method_destroy` | Optional. UI5 mutator method that removes the previous nested content before inserting the new one. |

`method_insert` and `method_destroy` are UI5 methods of the anchor control. Which ones depends on the anchor's aggregation, the named list of child controls the nested view goes into:

| Anchor control          | Typical `method_insert`     | Typical `method_destroy`        |
| ----------------------- | --------------------------- | ------------------------------- |
| `Page`, `Panel`         | `addContent`                | `removeAllContent`              |
| `VBox`, `HBox`          | `addItem`                   | `removeAllItems`                |
| `FlexibleColumnLayout`  | `addMidColumnPage`          | `removeAllMidColumnPages`       |
| `FlexibleColumnLayout`  | `addEndColumnPage`          | `removeAllEndColumnPages`       |
| `FlexibleColumnLayout`  | `addBeginColumnPage`        | `removeAllBeginColumnPages`     |

The previous nested view is destroyed on every `nest_view_display( )`, with or without `method_destroy`, so consecutive calls never stack. What `method_destroy` decides is the anchor's *other* content: with it, the aggregation is emptied first; without it, whatever else the anchor holds stays in place next to the new nested view.

## Independent Re-rendering

Nested views re-render only what changed. Three calls, by what they replace:

| Call                              | What it does                                                                                  |
| --------------------------------- | --------------------------------------------------------------------------------------------- |
| `client->view_display( ... )`     | Replaces the main view's XML. The anchor is recreated, so any nested content is lost too.    |
| `client->nest_view_display( ... )`| Replaces only the nested view. The main view stays on screen.                                |
| `client->nest_view_destroy( )`    | Removes the nested view from the frontend without touching the main view.                    |

The main view has the matching `client->view_destroy( )`; the second nested slot has `nest2_view_display( )` and `nest2_view_destroy( )`.

A rule of thumb:

- **Layout changed** (different controls, new columns, new sections) → `view_display` / `nest_view_display`.
- **Only the data changed** (a flag flipped, a row added to a bound table) → **nothing**. The framework compares the model before and after `main( )` and pushes the difference into every rendered view by itself.

`Z2UI5_CL_SMP_APP_065` shows the options on one screen, one button per call.

## Master-Detail with `FlexibleColumnLayout`

A master list on the left, detail content on the right: `sap.f.FlexibleColumnLayout` is the standard container, and the detail view is nested into its middle column.

```abap
CLASS zcl_sample_nest_fcl DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    TYPES:
      BEGIN OF ty_s_row,
        title    TYPE string,
        selected TYPE abap_bool,
      END OF ty_s_row.

    DATA t_tab     TYPE STANDARD TABLE OF ty_s_row WITH EMPTY KEY.
    DATA t_tab2    TYPE STANDARD TABLE OF ty_s_row WITH EMPTY KEY.
    DATA mv_layout TYPE string VALUE `OneColumn`.

  PROTECTED SECTION.
    DATA client TYPE REF TO z2ui5_if_client.

    METHODS view_display_master.
    METHODS view_display_detail.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_nest_fcl IMPLEMENTATION.

  METHOD z2ui5_if_app~main.

    me->client = client.

    IF client->check_on_init( ).
      t_tab = VALUE #( ( title = `Order 4711` )
                       ( title = `Order 4712` )
                       ( title = `Order 4713` ) ).
      view_display_master( ).
    ELSEIF client->check_on_navigated( ).
      view_display_master( ).
    ELSEIF client->check_on_event( `SELCHANGE` ).
      DATA(ls_row) = VALUE #( t_tab[ selected = abap_true ] OPTIONAL ).
      t_tab2 = VALUE #( ( title = |{ ls_row-title } - item 10| )
                        ( title = |{ ls_row-title } - item 20| ) ).
      mv_layout = `TwoColumnsMidExpanded`.
      view_display_detail( ).
    ENDIF.

  ENDMETHOD.

  METHOD view_display_master.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`
            )->a( n = `xmlns:f`   v = `sap.f`

            )->ele( `Page`
                )->a( n = `title` v = `abap2UI5 - Master Detail`

                )->ele( n = `FlexibleColumnLayout` ns = `f`
                    )->a( n = `layout` v = client->_bind( mv_layout )
                    )->a( n = `id`     v = `test`                     " anchor

                    )->ele( n = `beginColumnPages` ns = `f`
                        )->ele( `List`
                            )->a( n = `mode`            v = `SingleSelectMaster`
                            )->a( n = `items`           v = client->_bind( t_tab )
                            )->a( n = `selectionChange` v = client->_event( `SELCHANGE` )

                            )->ele( `items`
                                )->tag( `StandardListItem`
                                    )->a( n = `title`    v = `{TITLE}`
                                    )->a( n = `selected` v = `{SELECTED}` ).

    client->view_display( view->stringify( ) ).

  ENDMETHOD.

  METHOD view_display_detail.

    DATA(nested) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

            )->ele( `Page`
                )->a( n = `title` v = `Nested View`

                )->ele( `List`
                    )->a( n = `items` v = client->_bind( t_tab2 )

                    )->ele( `items`
                        )->tag( `StandardListItem`
                            )->a( n = `title` v = `{TITLE}` ).

    client->nest_view_display(
        val            = nested->stringify( )
        id             = `test`
        method_insert  = `addMidColumnPage`
        method_destroy = `removeAllMidColumnPages` ).

  ENDMETHOD.

ENDCLASS.
```

Selecting a row keeps the master list in place, slides the FCL's middle column
in, and builds and sends only the detail view. The `id="test"` on the
`FlexibleColumnLayout` is the anchor; the only difference from the pattern
above is the mutator, `addMidColumnPage` instead of `addContent`.

The demo depends on two details:

- **`mode="SingleSelectMaster"` on the list.** A `sap.m.List` defaults to
  `mode="None"`, where nothing is selectable and `selectionChange` never
  fires: the click does nothing and no error appears.
- **`view_display_master( )` under `check_on_navigated( )` as well.** `check_on_init( )`
  is true once per app instance; a value help or a sub-app returning raises
  `check_on_navigated( )` alone, and without that branch the screen keeps
  showing whatever the other app left there. See
  [App Structure](/cookbook/event_navigation/life_cycle#returning-from-a-sub-app-hits-check-on-navigated-not-check-on-init).

The layout is bound editable (`mv_layout`), so events like *full-screen mode* or *close detail* only update `mv_layout`; the changed model reaches the client with the response. The FCL transitions itself; no view is rebuilt.

End-to-end samples:

- `Z2UI5_CL_SMP_APP_097` — list master, `sap.ui.table.Table` in the detail with sort/filter/row actions.
- `Z2UI5_CL_SMP_APP_098` — the three-column FCL: list, detail and detail-of-detail, with the navigation that opens each one.

## Refreshing After Data Changes

All bound data lives in a **single client-side model**, whichever view a binding was built in: `client->_bind( ... )` always writes to that one root model. When the ABAP data changes, the framework sends the new values to every rendered view — main, nested, second nested — with the response of the roundtrip that changed them.

```abap
DELETE t_tab2 WHERE title = ls_arg-title.
```

That is the whole handler: the row is gone from the nested table on the next
response.

## Two Levels of Nesting

A second nested view covers master / detail / detail-of-detail flows. It has its own method:

```abap
METHOD view_display_detail_detail.
  DATA(nested) = z2ui5_cl_ui5_view_builder=>factory(
      )->ele( n = `View` ns = `mvc`
          )->a( n = `xmlns`     v = `sap.m`
          )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

          )->ele( `Page`
              )->a( n = `title` v = `Nested View`

              )->tag( `Text`
                  )->a( n = `text` v = client->_bind( mv_title ) ).

  client->nest2_view_display(
    val            = nested->stringify( )

    id             = `test`
    method_insert  = `addEndColumnPage`
    method_destroy = `removeAllEndColumnPages` ).
ENDMETHOD.
```

`nest2_view_display` works like `nest_view_display` but targets the second level — typically the FCL's *end* column. Its anchor is a control of the main view or of the first nested view. `Z2UI5_CL_SMP_APP_098` walks through all three columns: a list selects a row, a row-action navigates to the end column, the layout switches to `ThreeColumnsEndExpanded`.

## When to Use Nested Views (and When Not To)

| Situation                                                       | Approach                                                                              |
| --------------------------------------------------------------- | ------------------------------------------------------------------------------------- |
| Different visual sections that update at different rates        | Nested views — re-render each piece on its own                                       |
| Master-detail, FCL columns, drill-down navigation               | Nested views — the canonical use case                                                |
| A side panel that toggles open/closed but keeps the page intact | Nested views                                                                          |
| Building one view from helper methods (still rendered as one)   | Plain ABAP composition — pass nodes between methods, no `nest_view_display` needed   |
| One full screen replacing another                               | `view_display` with the new view (or `nav_app_call` for a separate app)              |

Start with plain composition: helper methods that take a parent node and add children to it. Use nested views once the UI has sub-areas that update independently.

## Tips

- The anchor id must be unique in the main view. The framework calls `byId` on the rendered view to find it; duplicate ids break the lookup.
- The previous nested view is destroyed on every call. Pass `method_destroy` when the anchor should be emptied of everything else as well, and give the nested view a container of its own, so that emptying it takes nothing else along.
- Build the nested view in its own method (e.g. `view_display_detail`) and call it both from the initial render and from event handlers.
- If a nested view does not pick up a data change, the value did not change on the ABAP side of the roundtrip — the push itself is automatic. If a control is missing, call `nest_view_display( )` again.
- For large apps, `Z2UI5_CL_SMP_APP_104` loads each detail screen from a separate `z2ui5_if_app` class and renders it into the nested slot — an advanced pattern.

`Z2UI5_CL_SMP_APP_065`, `Z2UI5_CL_SMP_APP_097`, `Z2UI5_CL_SMP_APP_098`, `Z2UI5_CL_SMP_APP_104` and `Z2UI5_CL_SMP_APP_176` cover every variation above.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basic Example (nest_view_display) | [`Z2UI5_CL_SMP_APP_065`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_065.clas.abap) |
| Embed Another App's View | [`Z2UI5_CL_SMP_APP_104`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_104.clas.abap) |
| Master-Detail with FlexibleColumnLayout | [`Z2UI5_CL_SMP_APP_097`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_097.clas.abap) |
| Three Columns with FlexibleColumnLayout | [`Z2UI5_CL_SMP_APP_098`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_098.clas.abap) |
| Dynamic Content in a Nested View | [`Z2UI5_CL_SMP_APP_176`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_176.clas.abap) |

<!-- samples:end -->
