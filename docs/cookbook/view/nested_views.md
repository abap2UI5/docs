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

A **nested view** is a separate XML view rendered into a control of the main view, the *anchor*. Only the nested view is re-rendered; the main view stays on screen. Use it for master-detail screens, side panels, tab content and any part of the UI that is rebuilt without rebuilding the page.

The idea is that of SAPUI5's [nested views](https://ui5.sap.com/#/api/sap.ui.core.mvc.XMLView) (`<mvc:XMLView viewName="..."/>`), but no static view file is referenced: the app builds the XML in ABAP at runtime and names the anchor.

## The Basic Pattern

Two parts:

1. **An anchor in the main view** — a container control with an `id`.
2. **A `nest_view_display( )` call** — sends the nested view and names the anchor.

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

                      )->tag( `Button`
                          )->a( n = `text`  v = `Re-render only the nested view`
                          )->a( n = `press` v = client->_event( `NEST` )
                      )->tag( `VBox`
                          )->a( n = `id` v = `test` ).        " <-- the anchor id

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `NEST` ).

      " 2) Nested view, built like any other view
      DATA(nested) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Panel`
                  )->a( n = `headerText` v = `Nested View`

                  )->tag( `Input`
                      )->a( n = `value` v = client->_bind( mv_input_nest )
                  )->tag( `Button`
                      )->a( n = `text`  v = `event`
                      )->a( n = `press` v = client->_event( `TEST` ) ).

      client->nest_view_display(
          val            = nested->stringify( )
          id             = `test`              " target the anchor
          method_insert  = `addItem`           " UI5 mutator on that control
          method_destroy = `removeAllItems` ). " and the one that clears it first

    ELSEIF client->check_on_event( `TEST` ).
      client->message_toast_display( |nested input: { mv_input_nest }| ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

The button press leaves the main view as it is. The frontend calls `removeAllItems( )` and then `addItem( ... )` on the `VBox` with the id `test`, and the nested view appears inside it. Its *event* button shows the nested input's value in a toast: both views share one model.

Two things to copy from this example:

- **The anchor is an empty container of its own.** `method_destroy` empties the whole aggregation: with the `Page` as the anchor and `removeAllContent`, the button would disappear on the first click.
- **The nested view starts with a `Panel`, not a `Page`.** A `Page` fills the height of its parent, and a `VBox` has none to give: only the title bar would show. Use a `Page` where the anchor has a height, as a column of a `FlexibleColumnLayout` does.

## `nest_view_display` Parameters

| Parameter        | Meaning                                                                                            |
| ---------------- | -------------------------------------------------------------------------------------------------- |
| `val`            | The nested view's XML, produced by `stringify( )`.                                                 |
| `id`             | The id of the anchor. A control of a popup or popover cannot be the anchor.                        |
| `method_insert`  | The UI5 method of the anchor that adds the nested view (e.g. `addContent`).                        |
| `method_destroy` | Optional. The UI5 method of the anchor that empties its aggregation first.                         |

Both methods depend on the anchor's aggregation, the named list of child controls the nested view goes into:

| Anchor control          | Typical `method_insert`     | Typical `method_destroy`        |
| ----------------------- | --------------------------- | ------------------------------- |
| `Page`, `Panel`         | `addContent`                | `removeAllContent`              |
| `VBox`, `HBox`          | `addItem`                   | `removeAllItems`                |
| `FlexibleColumnLayout`  | `addMidColumnPage`          | `removeAllMidColumnPages`       |
| `FlexibleColumnLayout`  | `addEndColumnPage`          | `removeAllEndColumnPages`       |
| `FlexibleColumnLayout`  | `addBeginColumnPage`        | `removeAllBeginColumnPages`     |

If no control has the `id`, or it has no method `method_insert`, the nested view is discarded: nothing appears on the screen, and the error is in the browser console only.

The previous nested view is destroyed on every `nest_view_display( )`, with or without `method_destroy`, so calls never stack. `method_destroy` decides about the anchor's *other* content: with it, the aggregation is emptied; without it, that content stays next to the new nested view.

## Independent Re-rendering

| Call                              | What it does                                                                                  |
| --------------------------------- | --------------------------------------------------------------------------------------------- |
| `client->view_display( ... )`     | Replaces the main view. The nested views in it are gone too; display them again.             |
| `client->nest_view_display( ... )`| Replaces only the nested view. The main view stays on screen.                                |
| `client->nest_view_destroy( )`    | Removes the nested view. The main view stays on screen.                                      |

The matching call for the main view is `client->view_destroy( )`. A [second nested view](#two-levels-of-nesting) has `nest2_view_display( )` and `nest2_view_destroy( )`.

When to call what:

- **Layout changed** (different controls, new columns, new sections) → `view_display` / `nest_view_display`.
- **Only the data changed** (a flag flipped, a row added to a bound table) → **nothing**. The framework sends changed data to every rendered view by itself.

`Z2UI5_CL_SMP_APP_065` has one button per option.

## Master-Detail with `FlexibleColumnLayout`

`sap.f.FlexibleColumnLayout` shows a master list on the left and the detail on the right. The detail is a nested view in the middle column.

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
      IF mv_layout <> `OneColumn`.
        view_display_detail( ).
      ENDIF.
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

Selecting a row sends only the detail view; the master list stays in place and
the middle column slides in. The anchor is the `FlexibleColumnLayout` itself,
and the insert method is `addMidColumnPage` instead of `addItem`.

The example depends on two details:

- **`mode="SingleSelectMaster"` on the list.** A `sap.m.List` defaults to
  `mode="None"`, where `selectionChange` never fires: the click does nothing and
  no error appears.
- **Both views under `check_on_navigated( )` as well.** `check_on_init( )`
  is true once per app instance. When a value help or a sub-app returns, only
  `check_on_navigated( )` is true; without that branch the screen keeps
  showing what the other app left there. Display the detail after the master,
  because the new master comes up with an empty middle column. See
  [App Structure](/cookbook/event_navigation/life_cycle#returning-from-a-sub-app-hits-check-on-navigated-not-check-on-init).

The layout is bound, so an event like *full-screen mode* or *close detail* only sets `mv_layout` (`MidColumnFullScreen`, `OneColumn`); no view is rebuilt.

End-to-end samples:

- `Z2UI5_CL_SMP_APP_097` — list master, `sap.ui.table.Table` in the detail with sort/filter/row actions.
- `Z2UI5_CL_SMP_APP_098` — three columns: list, detail and detail-of-detail, with the navigation that opens each one.

## Refreshing After Data Changes

The main view and the nested views share one model, and the response of a roundtrip brings changed values to all of them. Deleting a row of the nested table, with its title sent as the event argument, takes one line in the handler and no display call:

```abap
DELETE t_tab2 WHERE title = client->get_event_arg( ).
```

## Two Levels of Nesting

A second nested view, for master / detail / detail-of-detail, has its own method, `nest2_view_display`. Added to the class above, with a public attribute `mv_title`:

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

The event handler sets `mv_title`, sets `mv_layout` to `ThreeColumnsEndExpanded` and calls this method; without the layout the end column stays hidden.

The parameters are those of `nest_view_display`. The anchor is a control of the main view or of the first nested view. Inside the first nested view, the second one is gone when the first is displayed again. `Z2UI5_CL_SMP_APP_098` has all three columns.

## When to Use Nested Views (and When Not To)

| Situation                                                       | Approach                                                                              |
| --------------------------------------------------------------- | ------------------------------------------------------------------------------------- |
| Different visual sections that update at different rates        | Nested views — re-render each piece on its own                                       |
| Master-detail, FCL columns, drill-down navigation               | Nested views                                                                          |
| A side panel that toggles open/closed but keeps the page intact | Nested views                                                                          |
| Building one view from helper methods (still rendered as one)   | Plain ABAP composition — pass nodes between methods, no `nest_view_display` needed   |
| One full screen replacing another                               | `view_display` with the new view (or `nav_app_call` for a separate app)              |

Start with plain composition. Use nested views once parts of the UI are rebuilt independently.

## Tips

- Build the nested view in a method of its own (e.g. `view_display_detail`), so the navigation branch and the event handlers can both call it.
- If a nested view does not show a data change, check whether the value changed in ABAP; sending it is automatic. If a control is missing, call `nest_view_display( )` again.
- For large apps, `Z2UI5_CL_SMP_APP_104` takes each detail screen from a separate `z2ui5_if_app` class and renders it as a nested view.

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
