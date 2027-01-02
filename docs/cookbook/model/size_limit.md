---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_071
description: The UI5 model size limit in abap2UI5 - why a list binding stops at 100 rows, and cs_event-set_size_limit to raise or reset it per view slot.
---
# More than 100 Rows

By default most controls show only the first `100` entries of a bound internal table, without an error. The frontend action `SET_SIZE_LIMIT` raises or resets this [limit of the UI5 model](https://ui5.sap.com/#/api/sap.ui.model.Model%23methods/setSizeLimit) from ABAP.

| Control | Stops at 100 |
|---|---|
| `ComboBox`, `sap.m.Table`, `sap.m.List` and any control not listed below | yes |
| `sap.m.Tree` | yes, rows of opened nodes included |
| `sap.m.Table` or `sap.m.List` with `growing` | no |
| `sap.ui.table.Table` | no |

## Set the Limit
The first argument is the new limit, the second the view: `client->cs_view-main`, `-nested`, `-nested2`, `-popup` or `-popover`.
```abap
client->follow_up_action(
    val   = client->cs_event-set_size_limit
    t_arg = VALUE #(
        ( `1000` )
        ( client->cs_view-main ) ) ).
```
Each binding of the main view then shows up to 1000 entries. Put the call into the same branch as `view_display( )` or `popup_display( )`. The limit stays in effect when the view is built again, until you reset it or leave the app.

## Reset the Limit
To restore the default of `100`, pass only the view:
```abap
client->follow_up_action(
    val   = client->cs_event-set_size_limit
    t_arg = VALUE #( ( client->cs_view-main ) ) ).
```

## Complete Example
A `ComboBox` with 105 entries stops at entry 100 until the user raises the limit. The form changes the limit and the number of entries:
```abap
CLASS zcl_sample_size_limit DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    TYPES:
      BEGIN OF ty_s_combo,
        key  TYPE string,
        text TYPE string,
      END OF ty_s_combo.
    DATA t_combo         TYPE STANDARD TABLE OF ty_s_combo WITH EMPTY KEY.
    DATA mv_size_limit   TYPE i VALUE 100.
    DATA mv_combo_number TYPE i VALUE 105.
    DATA mv_selected     TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_size_limit IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      CLEAR t_combo.
      DO mv_combo_number TIMES.
        INSERT VALUE #( key = sy-index text = sy-index ) INTO TABLE t_combo.
      ENDDO.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:mvc`  v = `sap.ui.core.mvc`
              )->a( n = `xmlns:core` v = `sap.ui.core`
              )->a( n = `xmlns:form` v = `sap.ui.layout.form`

              )->ele( `Page`
                  )->a( n = `title` v = `Size Limit Demo`

                  )->ele( n = `SimpleForm` ns = `form`
                      )->a( n = `title`    v = `Settings`
                      )->a( n = `editable` b = abap_true

                      )->ele( n = `content` ns = `form`
                          )->tag( `Label`
                              )->a( n = `text` v = `setSizeLimit`
                          )->tag( `Input`
                              )->a( n = `value` v = client->_bind( mv_size_limit )
                          )->tag( `Button`
                              )->a( n = `text`  v = `update size limit`
                              )->a( n = `press` v = client->_event( `UPDATE_LIMIT` )
                          )->tag( `Label`
                              )->a( n = `text` v = `Number of Entries`
                          )->tag( `Input`
                              )->a( n = `value` v = client->_bind( mv_combo_number )
                          )->tag( `Button`
                              )->a( n = `text`  v = `update number of entries`
                              )->a( n = `press` v = client->_event( `UPDATE_MODEL` )
                          )->tag( `Label`
                              )->a( n = `text` v = `ComboBox`
                          )->ele( `ComboBox`
                              )->a( n = `items`       v = client->_bind( t_combo )
                              )->a( n = `selectedKey` v = client->_bind( mv_selected )

                              )->tag( n = `Item` ns = `core`
                                  )->a( n = `key`  v = `{KEY}`
                                  )->a( n = `text` v = `{TEXT}` ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `UPDATE_LIMIT` ).
      client->follow_up_action(
          val   = client->cs_event-set_size_limit
          t_arg = VALUE #( ( CONV #( mv_size_limit ) ) ( client->cs_view-main ) ) ).
      client->message_toast_display( `Size limit updated` ).

    ELSEIF client->check_on_event( `UPDATE_MODEL` ).
      CLEAR t_combo.
      DO mv_combo_number TIMES.
        INSERT VALUE #( key = sy-index text = sy-index ) INTO TABLE t_combo.
      ENDDO.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

Neither event branch calls `view_display( )`: the limit and the refilled table
reach the view on screen without it.

## Other Views
Popups, popovers and nested views take the same call with another view:
```abap
" Popup
client->follow_up_action(
    val   = client->cs_event-set_size_limit
    t_arg = VALUE #( ( `500` ) ( client->cs_view-popup ) ) ).

" Popover
client->follow_up_action(
    val   = client->cs_event-set_size_limit
    t_arg = VALUE #( ( `500` ) ( client->cs_view-popover ) ) ).

" Nested view
client->follow_up_action(
    val   = client->cs_event-set_size_limit
    t_arg = VALUE #( ( `500` ) ( client->cs_view-nested ) ) ).
```

::: warning The main view and the two nested views share one limit
The main view and the nested views share **one** model; only the popup and the
popover have their own. The **largest** limit set for `cs_view-main`, `-nested`
or `-nested2` applies to all three. To get back to `100`, reset every one of
them that has a limit.
:::

::: tip **When to raise it**
Raise the limit only as high as needed: large bindings need more memory in the browser and render slowly. For very large tables, send one page at a time: [Paging in the App](/cookbook/model/tables#paging-in-the-app).
:::

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Model setSizeLimit for Large Tables (A) | [`Z2UI5_CL_SMP_APP_071`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_071.clas.abap) |

<!-- samples:end -->
