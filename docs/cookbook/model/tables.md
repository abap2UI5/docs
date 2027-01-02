---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_011
  - z2ui5_cl_smp_app_019
  - z2ui5_cl_smp_app_006
  - z2ui5_cl_smp_app_045
  - z2ui5_cl_smp_app_053
  - z2ui5_cl_smp_app_059
  - z2ui5_cl_smp_app_070
  - z2ui5_cl_smp_app_160
  - z2ui5_cl_smp_app_143
  - z2ui5_cl_smp_app_459
description: Tables in abap2UI5 - binding an internal table to a UI5 table, editable cells, which row was clicked, selection, sorting and filtering, nested structures, and the working samples for each.
---
# Tables

An internal table becomes a UI5 table in two steps: bind the table to the
`items` of the control, and describe **one** row. UI5 repeats that row for
every line of the internal table.

| I want to… | Section |
| --- | --- |
| show an internal table | [Basic Table](#basic-table) |
| let the user edit cells | [Editable](#editable) |
| switch between display and edit | [Switching Between Display and Edit](#switching-between-display-and-edit) |
| color rows by status | [Status Colors](#status-colors) |
| know which row was clicked | [Which Row Was Clicked](#which-row-was-clicked) |
| know which cell was changed | [Events on Cell Level](#events-on-cell-level) |
| let the user select rows, add and delete rows | [Selection](#selection) |
| sort or filter | [Sorting and Filtering](#sorting-and-filtering) |
| group rows | [Grouping Rows](#grouping-rows) |
| let the user reorder rows | [Reordering Rows by Drag and Drop](#reordering-rows-by-drag-and-drop) |
| keep the user's filters over a rebuild | [Keeping Column Filters and Sort Order](#keeping-column-filters-and-sort-order) |
| let the user copy rows with `Ctrl+C` | [Copying to the Clipboard](#copying-to-the-clipboard) |
| show a long table | [Growing](#growing) |
| show a table too large to send whole | [Paging in the App](#paging-in-the-app) |

## Basic Table
A simple table bound to a UI5 control:
```abap
CLASS zcl_sample_table DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    TYPES:
      BEGIN OF ty_row,
        count      TYPE i,
        value      TYPE string,
        descr      TYPE string,
      END OF ty_row.
    DATA mt_itab TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_table IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      " the branch runs again on every return, so fill the table only once
      IF mt_itab IS INITIAL.
        DO 100 TIMES.
          INSERT VALUE #(
            count = sy-index
            value = `red`
            descr = `this is a description` ) INTO TABLE mt_itab.
        ENDDO.
      ENDIF.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->ele( `Table`
                      )->a( n = `items` v = client->_bind( mt_itab )

                      )->ele( `columns`
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `Count`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `Value`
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
                                      )->a( n = `text` v = `{COUNT}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{VALUE}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{DESCR}` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

Three lines carry the table:

- ``)->a( n = `items` v = client->_bind( mt_itab )`` binds the internal table.
  `items` is the *aggregation* of the table, UI5's word for the list of
  children a control holds.
- The `ColumnListItem` under `items` is the *template*: the one row that UI5
  copies for every line of `mt_itab`.
- `{COUNT}` inside the template is a path **relative to the row**. It reads
  the component `count` of the line this copy stands for. The name is the
  ABAP component name in upper case, in braces.

![An internal table attribute is bound with _bind( ), becomes the items of the Table control, and one ColumnListItem template is repeated per row with paths like {COUNT} relative to the row; typed cells and ticked rows come back into the same table](/cookbook/model/table-binding.svg)

## Editable

To make the cells editable, put an input control into the row template
instead of a `Text`. Only the three cells of the example above change:

```abap
)->ele( `cells`
    )->tag( `Input`
        )->a( n = `value` v = `{COUNT}`
    )->tag( `Input`
        )->a( n = `value` v = `{VALUE}`
    )->tag( `Input`
        )->a( n = `value` v = `{DESCR}` ).
```

The table binding stays the same `_bind( mt_itab )`.

A `SORTED` or `HASHED` table can be edited as well, from abap2UI5 1.152.0 on.
An edit that changes the sort key moves the row to its new place. An edit that
gives a row the unique key of another one is refused, see
[When a Value Does Not Convert](/cookbook/model/binding#when-a-value-does-not-convert).

### Switching Between Display and Edit

Bind `editable` of every cell to **one** public `abap_bool` of the class and
toggle that. `_bind( )` writes an absolute path, so it also works inside the
row template:

```abap
" in the toolbar of the table
)->tag( `ToggleButton`
    )->a( n = `text`    v = `Edit`
    )->a( n = `pressed` v = client->_bind( mv_edit ) )

" in the row template
)->tag( `Input`
    )->a( n = `value`    v = `{VALUE}`
    )->a( n = `editable` v = client->_bind( mv_edit ) )
```

The switch happens in the browser, without a roundtrip. When the app has to
lock the record first, use a `Button` with an event and set `mv_edit` in the
handler. When only some rows may be edited, bind `editable` to a field of the
row instead: `{EDITABLE}`.

## Which Row Was Clicked

Send a field of the row with the event. `${COUNT}` in the `arg` of
`_event( )` is resolved per row in the browser, so the handler receives the
value of the row the user clicked:

```abap
)->ele( `ColumnListItem`
    )->a( n = `type`  v = `Active`
    )->a( n = `press` v = client->_event( val = `ROW_PRESS`
                                          arg = `${COUNT}` )
```

```abap
ELSEIF client->check_on_event( `ROW_PRESS` ).
  DATA(lv_count) = client->get_event_arg( ).
  READ TABLE mt_itab INTO DATA(ls_row) WITH KEY count = CONV i( lv_count ).
```

Two spellings: `{COUNT}` in a property *shows* the field, `${COUNT}` in an
event argument *sends* it.
[Handling Events in ABAP](/cookbook/event_navigation/backend#source) lists everything an
argument can carry.

## Status Colors

Compute the state in ABAP as a field of the row: `Error`, `Warning`,
`Success`, `Information` or `None`. `highlight` of the row draws a colored bar
at its start, `state` of an `ObjectStatus` colors the text:

```abap
)->ele( `ColumnListItem`
    )->a( n = `highlight` v = `{STATE}`
    )->ele( `cells`
        )->tag( `ObjectStatus`
            )->a( n = `text`  v = `{STATUS}`
            )->a( n = `state` v = `{STATE}` )
```

Fill `state` in every row: an empty string is not a valid value.

## Nested Structures
For a nested structure, use `structure/component` as the binding path:
```abap
CLASS zcl_sample_nested_struc DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    TYPES:
      BEGIN OF ty_s_tab,
        product TYPE string,
        BEGIN OF s_details,
          create_date TYPE string,
          create_by   TYPE string,
        END OF s_details,
      END OF ty_s_tab.
    DATA mt_itab TYPE STANDARD TABLE OF ty_s_tab WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_nested_struc IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      mt_itab = VALUE #(
          ( product = `table` s_details = VALUE #( create_date = `01.01.2023` create_by = `Peter`  ) )
          ( product = `chair` s_details = VALUE #( create_date = `25.10.2022` create_by = `Frank`  ) )
          ( product = `sofa`  s_details = VALUE #( create_date = `12.03.2024` create_by = `George` ) ) ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Table`
                  )->a( n = `items` v = client->_bind( mt_itab )

                  )->ele( `columns`
                      )->ele( `Column`
                          )->tag( `Text`
                              )->a( n = `text` v = `Product`
                      )->end(
                      )->ele( `Column`
                          )->tag( `Text`
                              )->a( n = `text` v = `Created at`
                      )->end(
                      )->ele( `Column`
                          )->tag( `Text`
                              )->a( n = `text` v = `By`
                      )->end(

                  )->end(

                  )->ele( `items`
                      )->ele( `ColumnListItem`
                          )->ele( `cells`
                              )->tag( `Text`
                                  )->a( n = `text` v = `{PRODUCT}`
                              )->tag( `Text`
                                  )->a( n = `text` v = `{S_DETAILS/CREATE_DATE}`
                              )->tag( `Text`
                                  )->a( n = `text` v = `{S_DETAILS/CREATE_BY}` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Selection

A row's selection is data like any cell. Bind the item's `selected` property
to a boolean field of the row and set the table's `mode` to `SingleSelect`,
`SingleSelectLeft`, `SingleSelectMaster` or `MultiSelect`. The user's
selection is then written into that field before the next `main( )` runs, so
the handler reads the internal table and nothing else. In the default mode
`None` no row can be selected and `selected` is ignored. `selectionChange` is
the event for reacting to the click itself. A handler that only needs the
selection when a button is pressed does not need it:

```abap
CLASS zcl_sample_table_select DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    TYPES:
      BEGIN OF ty_s_row,
        selkz TYPE abap_bool,
        title TYPE string,
        value TYPE string,
      END OF ty_s_row.
    DATA t_tab TYPE STANDARD TABLE OF ty_s_row WITH EMPTY KEY.

  PROTECTED SECTION.
    DATA client TYPE REF TO z2ui5_if_client.

    METHODS view_display.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_table_select IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    me->client = client.

    IF client->check_on_init( ).
      t_tab = VALUE #( ( title = `entry 01` value = `red` )
                       ( title = `entry 02` value = `blue` )
                       ( title = `entry 03` value = `green` ) ).
      view_display( ).
    ELSEIF client->check_on_navigated( ).
      view_display( ).
    ELSEIF client->check_on_event( `SELECTED` ).
      DATA(lv_count) = REDUCE i( INIT n = 0 FOR ls IN t_tab WHERE ( selkz = abap_true ) NEXT n = n + 1 ).
      client->message_toast_display( |{ lv_count } selected| ).
    ELSEIF client->check_on_event( `ADD` ).
      INSERT VALUE #( title = |entry { lines( t_tab ) + 1 }| ) INTO TABLE t_tab.
    ELSEIF client->check_on_event( `DELETE` ).
      DELETE t_tab WHERE selkz = abap_true.
    ENDIF.

  ENDMETHOD.

  METHOD view_display.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

            )->ele( `Page`
                )->a( n = `title` v = `Selection`

                )->ele( `Table`
                    )->a( n = `items`           v = client->_bind( t_tab )
                    )->a( n = `mode`            v = `MultiSelect`
                    )->a( n = `selectionChange` v = client->_event( `SELECTED` )

                    )->ele( `headerToolbar`
                        )->ele( `OverflowToolbar`
                            )->tag( `Title`
                                )->a( n = `text` v = `Rows`
                            )->tag( `ToolbarSpacer`
                            )->tag( `Button`
                                )->a( n = `text`  v = `add`
                                )->a( n = `press` v = client->_event( `ADD` )
                            )->tag( `Button`
                                )->a( n = `text`  v = `delete selected`
                                )->a( n = `press` v = client->_event( `DELETE` )
                        )->end(
                    )->end(

                    )->ele( `columns`
                        )->ele( `Column`
                            )->tag( `Text`
                                )->a( n = `text` v = `Title`
                        )->end(
                        )->ele( `Column`
                            )->tag( `Text`
                                )->a( n = `text` v = `Value`
                        )->end(
                    )->end(

                    )->ele( `items`
                        )->ele( `ColumnListItem`
                            )->a( n = `selected` v = `{SELKZ}`
                            )->ele( `cells`
                                )->tag( `Text`
                                    )->a( n = `text` v = `{TITLE}`
                                )->tag( `Input`
                                    )->a( n = `value` v = `{VALUE}` ).

    client->view_display( view->stringify( ) ).

  ENDMETHOD.
ENDCLASS.
```

### Adding and Deleting Rows

The `ADD` and `DELETE` branches above are the whole recipe: change the
internal table and return. The framework compares the model before and after
`main( )` and pushes the difference, so the new row appears and the deleted
ones go without a `view_display( )`. Sample `Z2UI5_CL_SMP_APP_011` adds an
edit/display switch the same way: the cells bind `enabled` to a flag of the
row, and the handler sets the flag.

## Growing

A `sap.m.Table` renders every row of its binding at once. For a long table
set `growing`, and it renders `growingThreshold` rows and loads the next
batch on *More* — or, inside a `ScrollContainer` with `growingScrollToLoad`,
when the user scrolls to the end. The data is still sent whole; growing only
spreads the rendering. Sample `Z2UI5_CL_SMP_APP_006` is ten thousand rows
with a sticky header:

```abap
)->ele( `ScrollContainer`
    )->a( n = `height`   v = `70%`
    )->a( n = `vertical` b = abap_true
    )->ele( `Table`
        )->a( n = `items`               v = client->_bind( t_tab )
        )->a( n = `growing`             b = abap_true
        )->a( n = `growingThreshold`    v = `20`
        )->a( n = `growingScrollToLoad` b = abap_true
        )->a( n = `sticky`              v = `ColumnHeaders,HeaderToolbar`
```

A `sap.m.Table` without `growing` stops at 100 rows. Raise that limit with
`cs_event-set_size_limit`, see
[More than 100 Rows](/cookbook/model/size_limit). A growing table and a
`sap.ui.table.Table` are not cut there.

### Paging in the App

A table too large to send whole - thousands of rows from the database - is
paged by the app. Bind only the rows on screen, read them a page at a time,
and let a button ask for the next page with an ordinary event. `mt_rows`,
`mv_total` (`i`) and `mv_more` (`abap_bool`) are public attributes:

```abap
)->ele( `Table`
    )->a( n = `items` v = client->_bind( mt_rows )
    )->ele( `headerToolbar`
        )->ele( `OverflowToolbar`
            )->tag( `ObjectNumber`
                )->a( n = `number` v = client->_bind( mv_total )
                )->a( n = `unit`   v = `rows`
            )->tag( `ToolbarSpacer`
            )->tag( `Button`
                )->a( n = `text`    v = `More`
                )->a( n = `enabled` v = client->_bind( mv_more )
                )->a( n = `press`   v = client->_event( `MORE` )
```

The handler appends the next page and the framework pushes the new rows. The
table does not grow by itself, so the handler also raises the limit of 100
rows:

```abap
ELSEIF client->check_on_event( `MORE` ).
  SELECT carrid, connid, cityfrom, cityto
    FROM spfli
    ORDER BY carrid, connid
    INTO TABLE @DATA(lt_page)
    UP TO 50 ROWS
    OFFSET @( lines( mt_rows ) ).
  INSERT LINES OF lt_page INTO TABLE mt_rows.
  mv_more = xsdbool( lines( mt_rows ) < mv_total ).
  client->follow_up_action(
      val   = client->cs_event-set_size_limit
      t_arg = VALUE #( ( |{ nmax( val1 = 100 val2 = lines( mt_rows ) ) }| )
                       ( client->cs_view-main ) ) ).
ENDIF.
```

`OFFSET` exists from ABAP 7.51 on. When the app starts, read the first page the
same way, fill `mv_total` with a `SELECT COUNT( * )` and set `mv_more`. A sort
or a filter is the same again: an event, the first page read in the new order,
the total counted anew. For fixed pages instead of a growing list, replace the
rows in the handler and offer *Previous* and *Next*. The browser never holds
more than the rows the user asked for, and neither does the draft.

## Sorting and Filtering

A table can be sorted and filtered in two places: in ABAP, or in the browser.

### In the Backend

A sort button is an event. Its branch runs `SORT t_tab BY value`, and the
sorted table reaches the view with the response. The view is not sent again,
and the order survives the next roundtrip because it *is* the data
(`Z2UI5_CL_SMP_APP_006`). A search field works the same way with a `DELETE`
or a filtered re-read (`Z2UI5_CL_SMP_APP_045`, `Z2UI5_CL_SMP_APP_053`).

For a live search on every keystroke, use `liveChange` with
`s_ctrl-check_queue_last` and `check_no_busy`.
[Handling Events in ABAP](/cookbook/event_navigation/backend#the-per-wire-options-s-ctrl)
explains the two flags and `Z2UI5_CL_SMP_APP_059` shows them.

### In the Browser

`cs_event-binding_call` applies a filter or a sorter to the table in the
browser. A UI5 developer knows it as `getBinding( 'items' ).filter( … )`. The
model data stays untouched. The arguments are positional: id, aggregation,
method, then the method's own parameters. `filter` takes path, operator,
value1 and an optional value2; empty values clear the filter. `sort` takes
path, descending and group as `X` or empty; an empty path clears the sort:

```abap
" in a SearchField attribute: filters the table in the browser, no roundtrip
)->tag( `SearchField`
    )->a( n = `liveChange` v = client->follow_up_action(
                                 val   = client->cs_event-binding_call
                                 t_arg = VALUE #( ( `tab` ) ( `items` ) ( `filter` )
                                                  ( `TITLE` ) ( `Contains` ) ( `${$parameters>/newValue}` ) ) ) )
```

```abap
" scheduled after a handler: sort the rendered table by VALUE, descending
client->follow_up_action( val   = client->cs_event-binding_call
                          t_arg = VALUE #( ( `tab` ) ( `items` ) ( `sort` )
                                           ( `VALUE` ) ( `X` ) ) ).
```

The table needs an `id` (`tab` above) for the call to find it. A sort in the
browser changes only what the user sees: the internal table keeps its order,
and the next `view_display( )` shows that order again.

### Grouping Rows

A `sorter` with `group: true` in the `items` binding sorts by a field and
puts a header row in front of each new value. The path comes from
`_bind_path( )`, the sorter names the component in upper case:

```abap
)->a( n = `items` v = |\{ path: '{ client->_bind_path( mt_rows ) }', sorter: \{ path: 'SUPPLIER', group: true \} \}| )
```

It works for every `sap.m` list. For a `sap.ui.table.Table` and for
subtotals, compute the group rows in ABAP as sample `Z2UI5_CL_SMP_APP_544`
does.

### Keeping Column Filters and Sort Order

A `sap.ui.table.Table` loses the column filters and the sort order the user
set when a `view_display( )` rebuilds it. The invisible companion
`z2ui5:UITableExt` saves both before each roundtrip and applies them again,
column indicators included, after the rebuild:

```abap
page->tag( n = `UITableExt` ns = `z2ui5`
    )->a( n = `tableId` v = `Table1` ).
```

The view declares `xmlns:z2ui5="z2ui5.cc"`, and `tableId` is the `id` of the
table. `Z2UI5_CL_SMP_APP_143` is the complete app.

## Copying to the Clipboard

The UI5 plugin `sap.m.plugins.CopyProvider` copies the selected rows with
`Ctrl+C`. It needs UI5 1.110 or later and a page served over HTTPS. The
function it asks for, `extractData`, ships with the framework from 1.147.0 on.
Declare the namespaces and the module on the view:

```abap
)->a( n = `xmlns:core`    v = `sap.ui.core`
)->a( n = `xmlns:plugins` v = `sap.m.plugins`
)->a( n = `xmlns:app`     v = `http://schemas.sap.com/sapui5/extension/sap.ui.core.CustomData/1`
)->a( n = `core:require`  v = `{Clipboard: 'z2ui5/model/clipboard'}`
```

Then add the plugin to the table and name the fields each column copies. A
column without `app:bindings` is left out:

```abap
)->ele( `Table`
    )->a( n = `items` v = client->_bind( t_tab )
    )->a( n = `mode`  v = `MultiSelect`
    )->ele( `dependents`
        )->tag( n = `CopyProvider` ns = `plugins`
            )->a( n = `extractData` v = `Clipboard.extractData`
    )->end(
    )->ele( `columns`
        )->ele( `Column`
            )->a( n = `app:bindings` v = `NAME,PRODUCT_ID`
```

`Z2UI5_CL_SMP_APP_539` is the complete app with a copy button and the copying
of single cells, which needs UI5 1.119.

## Reordering Rows by Drag and Drop

A `DragDropInfo` in the table's `dragDropConfig` lets the user drag the rows.
Its `drop` event sends the two row positions, counted from 0, and `Before` or
`After`:

```abap
)->ele( `dragDropConfig`
    )->tag( n = `DragDropInfo` ns = `dnd`
        )->a( n = `sourceAggregation` v = `items`
        )->a( n = `targetAggregation` v = `items`
        )->a( n = `dropPosition`      v = `Between`
        )->a( n = `drop`              v = client->_event(
                                          val   = `REORDER`
                                          t_arg = VALUE #(
                                              ( `${$parameters>/draggedControl/oParent}.indexOfItem(${$parameters>/draggedControl})` )
                                              ( `${$parameters>/droppedControl/oParent}.indexOfItem(${$parameters>/droppedControl})` )
                                              ( `${$parameters>/dropPosition}` ) ) ) )
```

The view declares `xmlns:dnd="sap.ui.core.dnd"`. The handler moves the row in
the internal table, and the new order reaches the screen with the response.
`Z2UI5_CL_SMP_APP_459` has the complete handler.

## Events on Cell Level

A cell is a control, so it fires events like any other, and `t_arg` tells the
handler which row it was. Relative paths work inside the row template:
`${INDEX}` is a field of the row, and `$source` is the cell that fired.

```abap
)->tag( `Input`
    )->a( n = `value`  v = `{PL_TOTAL}`
    )->a( n = `submit` v = client->_event( val   = `PL_TOTAL_CHANGE`
                                           t_arg = VALUE #( ( `${INDEX}` )
                                                            ( `${$parameters>/value}` ) ) ) )
```

```abap
ELSEIF client->check_on_event( `PL_TOTAL_CHANGE` ).
  DATA(lv_index) = client->get_event_arg( ).
  DATA(lv_value) = client->get_event_arg( 2 ).
```

The edited value is already in the internal table at that point, because the
changed values are sent with the event. So the arguments tell you *where* the
edit happened; they do not carry it. `Z2UI5_CL_SMP_APP_160` reads five
arguments from one `sap.ui.table` cell, including the ids of the cell and of
its row.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Editable Cells, Add and Delete Rows | [`Z2UI5_CL_SMP_APP_011`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_011.clas.abap) |
| Selection Modes: Single and Multi Select | [`Z2UI5_CL_SMP_APP_019`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_019.clas.abap) |
| Large Table with Growing and ScrollContainer | [`Z2UI5_CL_SMP_APP_006`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_006.clas.abap) |
| Filter Rows in the Backend | [`Z2UI5_CL_SMP_APP_045`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_045.clas.abap) |
| Search in the Backend (SearchField) | [`Z2UI5_CL_SMP_APP_053`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_053.clas.abap) |
| Live Search over a Large Table | [`Z2UI5_CL_SMP_APP_059`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_059.clas.abap) |
| Full Example with sap.ui.table | [`Z2UI5_CL_SMP_APP_070`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_070.clas.abap) |
| Events on Cell Level | [`Z2UI5_CL_SMP_APP_160`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_160.clas.abap) |
| Keep Column Filters on Refresh (C) | [`Z2UI5_CL_SMP_APP_143`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_143.clas.abap) |
| Drag and Drop Rows (A) | [`Z2UI5_CL_SMP_APP_459`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_459.clas.abap) |

<!-- samples:end -->
