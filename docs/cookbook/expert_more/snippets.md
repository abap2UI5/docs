---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_493
  - z2ui5_cl_smp_app_495
  - z2ui5_cl_smp_app_004
description: Copy-paste starting points for the common app shapes - the skeleton, a selection screen, output from cl_demo_output, a basic table and a sortable table - each a complete class.
---
# Snippets

Copy-paste starting points for the common app shapes. Each snippet is a complete class — activate it and launch it by its name from the abap2UI5 landing page.

## Basic App Structure

Implement `z2ui5_if_app` and dispatch on the lifecycle phases with one `IF` / `ELSEIF` chain. Build the view in `check_on_navigated`, which is also true on the first start, and react to user actions in `check_on_event`.

```abap
CLASS zcl_sample_skeleton DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_skeleton IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `My App`

                  )->tag( `Text`
                      )->a( n = `text` v = `Hello World`
                  )->tag( `Button`
                      )->a( n = `text`  v = `Go`
                      )->a( n = `press` v = client->_event( `GO` ) ).

      client->view_display( view->stringify( ) ).
    ELSEIF client->check_on_event( `GO` ).
      client->message_box_display( `Button pressed!` ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Selection Screen

An input form: fields bound with `_bind` and a button that triggers backend logic. `valueFormat` makes the `DatePicker` hand over `20260131` instead of a text in the user's locale.

```abap
CLASS zcl_sample_selection DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA carrid   TYPE string.
    DATA connid   TYPE string.
    DATA fldate   TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_selection IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`
              )->a( n = `xmlns:form` v = `sap.ui.layout.form`

              )->ele( `Page`
                  )->a( n = `title` v = `Selection Screen`

                  )->ele( n = `SimpleForm` ns = `form`
                      )->a( n = `title`    v = `Selection Criteria`
                      )->a( n = `editable` b = abap_true

                      )->ele( n = `content` ns = `form`
                          )->tag( `Label`
                              )->a( n = `text` v = `Carrier ID`
                          )->tag( `Input`
                              )->a( n = `value` v = client->_bind( carrid )
                          )->tag( `Label`
                              )->a( n = `text` v = `Connection ID`
                          )->tag( `Input`
                              )->a( n = `value` v = client->_bind( connid )
                          )->tag( `Label`
                              )->a( n = `text` v = `Flight Date`
                          )->tag( `DatePicker`
                              )->a( n = `value`       v = client->_bind( fldate )
                              )->a( n = `valueFormat` v = `yyyyMMdd`

                      )->end(
                  )->end(

                  )->ele( `footer`
                      )->ele( `OverflowToolbar`
                          )->tag( `ToolbarSpacer`
                          )->tag( `Button`
                              )->a( n = `text`  v = `Execute`
                              )->a( n = `type`  v = `Emphasized`
                              )->a( n = `press` v = client->_event( `EXECUTE` ) ).

      client->view_display( view->stringify( ) ).
    ELSEIF client->check_on_event( `EXECUTE` ).
      " run the search with carrid / connid / fldate
      client->message_box_display(
          |Executing with { carrid } / { connid } / { fldate }| ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Write Output

Build the HTML with `cl_demo_output=>get( )` and render it with the UI5 `core:HTML` control. Useful for prototypes and for porting demo programs.

The minimal version; [Demo Output](/cookbook/expert_more/demo_output) has the full CSS block:

<!-- playground: no Run button — cl_demo_output is an on-premise class the transpiler does not implement -->
```abap
CLASS zcl_sample_write_output DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA html TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_write_output IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      cl_demo_output=>begin_section( `My Report` ).
      cl_demo_output=>write_data( sy-uname ).
      cl_demo_output=>write_data( sy-datum ).
      html = cl_demo_output=>get( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`
              )->a( n = `xmlns:core` v = `sap.ui.core`

              )->ele( `Page`
                  )->a( n = `title` v = `Write Output`

                  )->tag( n = `HTML` ns = `core`
                      )->a( n = `content` v = client->_bind( html ) ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Basic Table

A read-only table bound to an internal table, with three columns and one cell template per column.

```abap
CLASS zcl_sample_table_basic DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    TYPES:
      BEGIN OF ty_row,
        id    TYPE i,
        name  TYPE string,
        descr TYPE string,
      END OF ty_row.
    DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_table_basic IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      " the branch runs again on every return, so fill the table only once
      IF rows IS INITIAL.
        DO 20 TIMES.
          INSERT VALUE #( id    = sy-index
                          name  = |Item { sy-index }|
                          descr = `Sample row` ) INTO TABLE rows.
        ENDDO.
      ENDIF.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Basic Table`
                  )->ele( `Table`
                      )->a( n = `items` v = client->_bind( rows )

                      )->ele( `columns`
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `ID`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `Name`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `Description`
                          )->end(

                      )->end(

                      )->ele( `items`
                          )->ele( `ColumnListItem`
                              )->ele( `cells`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{ID}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{NAME}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{DESCR}` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Table with Sorting

`sap.m.Table` has no built-in column sorting. In abap2UI5, sorting (and filtering) is backend work: react to an event and `SORT` the internal table. The new order reaches the rendered view with the response — no re-render, nothing else to call:

```abap
CLASS zcl_sample_table_sort DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    TYPES:
      BEGIN OF ty_row,
        id     TYPE i,
        name   TYPE string,
        status TYPE string,
      END OF ty_row.
    DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_table_sort IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      " the branch runs again on every return, so fill the table only once
      IF rows IS INITIAL.
        DO 30 TIMES.
          INSERT VALUE #(
              id     = sy-index
              name   = |Item { sy-index }|
              status = COND #( WHEN sy-index MOD 2 = 0 THEN `open` ELSE `closed` )
            ) INTO TABLE rows.
        ENDDO.
      ENDIF.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Sortable Table`
                  )->ele( `Table`
                      )->a( n = `items` v = client->_bind( rows )
                      )->a( n = `growingThreshold` v = `10`
                      )->a( n = `sticky`           v = `ColumnHeaders`
                      )->a( n = `growing`          b = abap_true

                      )->ele( `headerToolbar`
                          )->ele( `Toolbar`
                              )->tag( `Title`
                                  )->a( n = `text` v = `Orders`
                              )->tag( `ToolbarSpacer`
                              )->tag( `Button`
                                  )->a( n = `text`  v = `Sort by Name`
                                  )->a( n = `press` v = client->_event( `SORT_NAME` )
                              )->tag( `Button`
                                  )->a( n = `text`  v = `Sort by Status`
                                  )->a( n = `press` v = client->_event( `SORT_STATUS` )

                          )->end(
                      )->end(

                      )->ele( `columns`
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `ID`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `Name`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `Status`
                          )->end(

                      )->end(

                      )->ele( `items`
                          )->ele( `ColumnListItem`
                              )->ele( `cells`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{ID}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{NAME}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{STATUS}` ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `SORT_NAME` ).

      SORT rows BY name.

    ELSEIF client->check_on_event( `SORT_STATUS` ).

      SORT rows BY status.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

For a personalization dialog (column visibility, multi-sort, grouped filters), use a `SmartTable` with variant management — see [Smart Controls](/cookbook/expert_more/smart_controls).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basics I — Hello World, the Smallest App | [`Z2UI5_CL_SMP_APP_493`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_493.clas.abap) |
| Basics III — Lifecycle: Init, Event, Navigated | [`Z2UI5_CL_SMP_APP_495`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_495.clas.abap) |
| Basics IV — Events, Views and Roundtrips | [`Z2UI5_CL_SMP_APP_004`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_004.clas.abap) |

<!-- samples:end -->
