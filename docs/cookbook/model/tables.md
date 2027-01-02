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

To show an internal table, bind it to the `items` of a UI5 table and describe
**one** row. UI5 repeats that row for every line of the internal table.

| I want to… | Section |
| --- | --- |
| show an internal table | [Basic Table](#basic-table) |
| let the user edit cells | [Editable](#editable) |
| switch between display and edit | [Switching Between Display and Edit](#switching-between-display-and-edit) |
| color rows by status | [Status Colors](#status-colors) |
| know which row was clicked | [Which Row Was Clicked](#which-row-was-clicked) |
| know which cell was changed | [Events on Cell Level](#events-on-cell-level) |
| let the user select rows | [Selection](#selection) |
| add and delete rows | [Adding and Deleting Rows](#adding-and-deleting-rows) |
| show a field of a nested structure | [Nested Structures](#nested-structures) |
| sort or filter | [Sorting and Filtering](#sorting-and-filtering) |
| group rows | [Grouping Rows](#grouping-rows) |
| show a total | [Totals Row](#totals-row) |
| let the user hide columns | [Hiding Columns](#hiding-columns) |
| make a table fit a phone | [Narrow Screens](#narrow-screens) |
| let the user reorder rows | [Reordering Rows by Drag and Drop](#reordering-rows-by-drag-and-drop) |
| keep the user's filters over a rebuild | [Keeping Column Filters and Sort Order](#keeping-column-filters-and-sort-order) |
| let the user copy rows with `Ctrl+C` | [Copying to the Clipboard](#copying-to-the-clipboard) |
| show a long table | [Growing](#growing) |
| show a table too large to send whole | [Paging in the App](#paging-in-the-app) |

## Basic Table
A `sap.m.Table` with three columns:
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

- ``)->a( n = `items` v = client->_bind( mt_itab )`` binds the internal table.
  `items` is an *aggregation*: a list of child controls.
- The `ColumnListItem` under `items` is the *template*: UI5 copies it for every
  line of `mt_itab`.
- `{COUNT}` inside the template is a path **relative to the row**: the name of
  the ABAP component in upper case, in braces.

![An internal table attribute is bound with _bind( ), becomes the items of the Table control, and one ColumnListItem template is repeated per row with paths like {COUNT} relative to the row; typed cells and ticked rows come back into the same table](/cookbook/model/table-binding.svg)

## Editable

Put an input control into the row template instead of a `Text`. Only the three
cells of the example above change:

```abap
)->ele( `cells`
    )->tag( `Input`
        )->a( n = `value` v = `{COUNT}`
    )->tag( `Input`
        )->a( n = `value` v = `{VALUE}`
    )->tag( `Input`
        )->a( n = `value` v = `{DESCR}` ).
```

The next event finds the edited values in `mt_itab`.

A `SORTED` or `HASHED` table can be edited as well, from abap2UI5 1.152.0 on.
An edit that changes the sort key moves the row to its new place. An edit that
gives a row the unique key of another one is refused, see
[When a Value Does Not Convert](/cookbook/model/binding#when-a-value-does-not-convert).

### Switching Between Display and Edit

Bind `editable` of every cell to **one** public `abap_bool` of the class. Use
`_bind( )` for it in the row template as well:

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

- The switch happens in the browser, without a roundtrip.
- When the app has to lock the record first, use a `Button` with an event and
  set `mv_edit` in the handler.
- When only some rows may be edited, bind `editable` to a field of the row:
  `{EDITABLE}`.

## Which Row Was Clicked

Send a key field of the row with the event, here `${COUNT}`. The handler
receives the value of the clicked row:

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
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.
```

Two spellings: `{COUNT}` in a property *shows* the field, `${COUNT}` in an
event argument *sends* it.
[Handling Events in ABAP](/cookbook/event_navigation/backend#source) lists everything an
argument can carry.

## Status Colors

Set a field of the row in ABAP to `Error`, `Warning`, `Success`, `Information`
or `None`. `highlight` of the row draws a colored bar at its start, `state` of
an `ObjectStatus` colors the text:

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

Bind `selected` of the row template to an `abap_bool` field of the row, and set
the `mode` of the table to `SingleSelect`, `SingleSelectLeft`,
`SingleSelectMaster` or `MultiSelect`. In the default mode `None` no row can be
selected and `selected` is ignored.

Every handler then finds the selection in the internal table. The event
`selectionChange` is only needed to react to the click itself:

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

### Selection in a Grid Table

A `sap.ui.table.Table` has no `selected` property per row. There are two ways:

- **A checkbox column**, the simpler one: a column whose template is a
  `CheckBox` with ``selected = `{SELKZ}` ``, and `selectionMode` `None` on the
  table. The handler reads the internal table as above, whatever the sort
  order. Sample `Z2UI5_CL_SMP_APP_070` does this.
- **The row selector of the table**: send the selected indices with the event of
  the button. The table needs an `id`, here `grid`:

```abap
)->a( n = `press` v = client->_event(
                          val = `READ`
                          arg = `$controller.slotValue('MAIN','grid','getSelectedIndices')` ) )
```

`client->get_event_arg( )` returns for example `[0,2]`. The indices count from 0
in the order **shown**: after the user sorts or filters in the browser they no
longer match the internal table. Use the checkbox column then.

### Adding and Deleting Rows

The buttons stand in the toolbar of the table, its `headerToolbar`. Change the
internal table in the handler and return, as the `ADD` and `DELETE` branches
above do. The view shows the change without a `view_display( )`. Sample
`Z2UI5_CL_SMP_APP_011` combines this with a switch between display and edit.

## Growing

With `growing` a `sap.m.Table` renders `growingThreshold` rows and adds the next
batch when the user presses *More*. Inside a `ScrollContainer` and with
`growingScrollToLoad`, it adds them when the user scrolls to the end. All rows
are still sent to the browser at once. Sample `Z2UI5_CL_SMP_APP_006` shows
10,000 rows with a sticky header:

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

A `sap.m.Table` without `growing` stops at 100 rows, see
[More than 100 Rows](/cookbook/model/size_limit). A growing table and a
`sap.ui.table.Table` do not.

Two effects on the buttons of the table:

- With `mode` `MultiSelect`, the checkbox in the header selects only the rows
  loaded so far, so *Delete Selected* leaves the others. For a few hundred rows,
  leave `growing` out and raise the [size limit](/cookbook/model/size_limit).
- A row appended at the end stays behind *More*. Insert it at the top:
  `INSERT VALUE #( ) INTO t_tab INDEX 1.`

### Paging in the App

When a table is too large to send as a whole, read one page at a time from the
database and let a button request the next one. `mt_rows`, `mv_total` (`i`) and
`mv_more` (`abap_bool`) are public attributes:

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

The handler appends the next page. It also raises the limit of 100 rows, because
the table has no `growing`:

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

- `OFFSET` exists from ABAP 7.51 on.
- **Start of the app:** read the first page the same way, fill `mv_total` with a
  `SELECT COUNT( * )` and set `mv_more`.
- **Sort or filter:** read the first page again with the new order or condition,
  and count the total again.
- **Fixed pages:** replace the rows in the handler instead of appending them,
  and offer *Previous* and *Next*.

## Sorting and Filtering

| | In the backend | In the browser |
| --- | --- | --- |
| Needs a roundtrip | yes | no |
| Changes the internal table | yes | no |
| Order kept after a `view_display( )` | yes | no |
| Finds rows that were not sent | yes, with a new read | no |

### In the Backend

- **Sort:** in the branch of the button event, run `SORT t_tab BY value` and
  return (`Z2UI5_CL_SMP_APP_006`).
- **Search or filter:** read the table again with the condition, or read it
  again and `DELETE` the rows that do not match (`Z2UI5_CL_SMP_APP_045`,
  `Z2UI5_CL_SMP_APP_053`). When the rows exist only in memory, keep all of them
  in a second, protected table and copy it before the `DELETE`.
- **Live search on every keystroke:** use `liveChange` with the
  [event options](/cookbook/event_navigation/backend#the-per-wire-options-s-ctrl)
  `check_queue_last` and `check_no_busy` (`Z2UI5_CL_SMP_APP_059`).

### In the Browser

`cs_event-binding_call` applies a filter or a sorter to the table in the
browser, like `getBinding( 'items' ).filter( … )` in UI5. The table needs an
`id`. The arguments are positional: id, aggregation, method, then:

| Method | Further arguments | Cleared by |
| --- | --- | --- |
| `filter` | path, operator, value1, optional value2 | empty values |
| `sort` | path, descending (`X` or empty), group (`X` or empty) | an empty path |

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

### Grouping Rows

A `sorter` with `group: true` in the `items` binding sorts by a field and puts a
header row in front of each new value:

```abap
)->a( n = `items` v = |\{ path: '{ client->_bind_path( mt_rows ) }', sorter: \{ path: 'SUPPLIER', group: true \} \}| )
```

It works for every `sap.m` list. For a `sap.ui.table.Table` and for
subtotals, compute the group rows in ABAP as sample `Z2UI5_CL_SMP_APP_544`
does.

### Totals Row

Every `Column` has a `footer`. Compute the total in ABAP and bind it there:

```abap
)->ele( `Column`
    )->a( n = `hAlign` v = `End`
    )->tag( `Text`
        )->a( n = `text` v = `Price`
    )->ele( `footer`
        )->tag( `Text`
            )->a( n = `text` v = client->_bind( mv_total )
    )->end(
)->end(
```

The browser does not recompute it: after a filter or a delete, set the attribute
again. Add up amounts
[per currency](/tutorials/everyday/report_export#step-3-show-the-result).

### Hiding Columns

Bind `visible` of each `Column` to a public `abap_bool`:

```abap
)->ele( `Column`
    )->a( n = `visible` v = client->_bind( s_cols-price )
```

To let the user choose, bind the same flags to the `CheckBox`es of a
[popup](/cookbook/popup_popover/popup). Header, cells and footer disappear
without a `view_display( )`.

### Narrow Screens

A `sap.m.Table` keeps every column on a phone. Give the less important ones a
`minScreenWidth`. On a narrower screen, `demandPopin` moves the cell under the
row, with the title of the column; without it the column is hidden:

```abap
)->ele( `Column`
    )->a( n = `minScreenWidth` v = `Tablet`
    )->a( n = `demandPopin`    b = abap_true
```

### Keeping Column Filters and Sort Order

A `sap.ui.table.Table` loses the column filters and the sort order of the user
when a `view_display( )` builds it again. The invisible control
`z2ui5:UITableExt` keeps both, including the indicators in the column headers:

```abap
page->tag( n = `UITableExt` ns = `z2ui5`
    )->a( n = `tableId` v = `Table1` ).
```

The view declares `xmlns:z2ui5="z2ui5.cc"`, and `tableId` is the `id` of the
table. `Z2UI5_CL_SMP_APP_143` is the complete app.

## Copying to the Clipboard

The UI5 plugin `sap.m.plugins.CopyProvider` copies the selected rows with
`Ctrl+C`. It needs UI5 1.110 or later, abap2UI5 1.147.0 or later and a page
served over HTTPS. Declare the namespaces and the module on the view:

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
the internal table, see `Z2UI5_CL_SMP_APP_459`.

## Events on Cell Level

A control in a cell fires events like any other. Send a field of the row, here
`${INDEX}`, so that the handler knows the row:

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

The edited value is already in the internal table when the handler runs. The
arguments only tell *where* the edit happened. `Z2UI5_CL_SMP_APP_160` also sends
the ids of the cell (`${$source>/id}`) and of its row.

With `change` in a cell, a click on a button right after typing is lost, see
[Enter in an Input](/cookbook/event_navigation/backend#enter-in-an-input).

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
