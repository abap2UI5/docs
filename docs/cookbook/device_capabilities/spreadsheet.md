---
outline: [2, 4]
description: Upload an XLSX into an internal table and download an internal table as XLSX - in the backend with the export and import popups of the ui-toolkit add-on, the system's own XLSX APIs or abap2xlsx, or exported in the browser by the custom-controls add-on.
---
# Spreadsheet

Upload an XLSX into an internal table and download an internal table as XLSX, in one of four ways:

| Way | Import | Export | Needs |
|---|---|---|---|
| [the system's own APIs](#upload) | yes | [yes](#download) | the SAP standard classes in the snippets, or `XCO_CP_XLSX` in ABAP Cloud |
| popups of the [ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit) | [yes](#import-popup) | [yes](#export-popup) | the add-on |
| [abap2xlsx](#abap2xlsx) | not shown here | yes | abap2xlsx |
| [in the browser](#export-in-the-browser) | no | yes | the custom-controls add-on and SAPUI5 |

::: tip **Prefer the backend**
The first three ways work on the file in ABAP: they run on every UI5 release, OpenUI5 included, and can be unit tested.
:::

## Upload

Convert an uploaded XLSX file into an internal table. `lcl_help` is a local class of the app class:

::: code-group

<!-- playground: no Run button — calls lcl_help, and a class-local class has no abapGit file of its own -->
```abap
CLASS zcl_sample_upload DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mv_path  TYPE string.
    DATA mv_value TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_upload IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`       v = `sap.m`
              )->a( n = `xmlns:mvc`   v = `sap.ui.core.mvc`
              )->a( n = `xmlns:z2ui5` v = `z2ui5.cc`

              )->ele( `Page`
                  )->tag( n = `FileUploader` ns = `z2ui5`
                      )->a( n = `value`       v = client->_bind( mv_value )
                      )->a( n = `path`        v = client->_bind( mv_path )
                      )->a( n = `fileType`    v = `xlsx`
                      )->a( n = `placeholder` v = `filepath here...`
                      )->a( n = `upload`      v = client->_event( `UPLOAD` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `UPLOAD` ).

      DATA(lr_itab) = lcl_help=>itab_get_by_xlsx( mv_value ).
      ASSIGN lr_itab->* TO FIELD-SYMBOL(<lt_itab>).
      "further process with <lt_itab>...
      client->message_box_display( `xlsx uploaded` ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

```abap [lcl_help]
"val is a data URI: 'data:application/...;base64,<payload>'.
"cl_fdt_xl_spreadsheet (from the BRFplus framework) parses the XLSX binary
"and returns the first worksheet as a dynamic internal table.

CLASS lcl_help DEFINITION.

  PUBLIC SECTION.

    CLASS-METHODS itab_get_by_xlsx
      IMPORTING
        VALUE(val)    TYPE string
      RETURNING
        VALUE(result) TYPE REF TO data.

ENDCLASS.

CLASS lcl_help IMPLEMENTATION.

  METHOD itab_get_by_xlsx.

    SPLIT val AT `;` INTO DATA(lv_dummy) DATA(lv_data).
    SPLIT lv_data AT `,` INTO lv_dummy lv_data.

    DATA(lv_xdata) = cl_web_http_utility=>decode_x_base64( lv_data ).
    DATA(lo_excel) = NEW cl_fdt_xl_spreadsheet(
        document_name = `test`
        xdocument     = lv_xdata ).

    lo_excel->if_fdt_doc_spreadsheet~get_worksheet_names(
      IMPORTING worksheet_names = DATA(lt_worksheets) ).

    result = lo_excel->if_fdt_doc_spreadsheet~get_itab_from_worksheet( lt_worksheets[ 1 ] ).

  ENDMETHOD.

ENDCLASS.
```
:::

## Download

Convert an internal table to an XLSX file and download it:

::: code-group

```abap
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->tag( `Button`
                      )->a( n = `text`  v = `Download`
                      )->a( n = `press` v = client->_event( `DOWNLOAD` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `DOWNLOAD` ).

      TYPES:
        BEGIN OF ty_row,
          count TYPE i,
          value TYPE string,
          descr TYPE string,
        END OF ty_row.
      TYPES ty_tab TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.

      DATA(lt_tab) = VALUE ty_tab(
        ( count = `1` value = `red` descr = `this is a description` )
        ( count = `2` value = `red` descr = `this is a description` )
        ( count = `3` value = `red` descr = `this is a description` ) ).

      DATA(lv_file) = lcl_help=>xlsx_get_by_itab( lt_tab ).
      client->follow_up_action(
          val   = client->cs_event-download_b64_file
          t_arg = VALUE #( ( lv_file ) ( `test.xlsx` ) ) ).

    ENDIF.

  ENDMETHOD.
```

```abap [lcl_help]
"cl_salv_table derives a field catalog from the table structure,
"cl_salv_bs_lex writes the XLSX into an xstring,
"and the result is the data URI the browser downloads.

CLASS lcl_help DEFINITION.

  PUBLIC SECTION.
    CLASS-METHODS xlsx_get_by_itab
      IMPORTING
        VALUE(val)    TYPE STANDARD TABLE
      RETURNING
        VALUE(result) TYPE string.

ENDCLASS.

CLASS lcl_help IMPLEMENTATION.

  METHOD xlsx_get_by_itab.

    DATA(lt_data) = REF #( val ).

    FIELD-SYMBOLS: <tab> TYPE STANDARD TABLE.
    ASSIGN lt_data->* TO <tab>.
    TRY.
        cl_salv_table=>factory(
        EXPORTING
          list_display = abap_false
        IMPORTING
          r_salv_table = DATA(lo_salv)
        CHANGING
          t_table      = <tab> ).

        DATA(lt_fcat) = cl_salv_controller_metadata=>get_lvc_fieldcatalog(
                                 r_columns      = lo_salv->get_columns( )
                                 r_aggregations = lo_salv->get_aggregations( ) ).
      CATCH cx_salv_msg.
        RETURN.
    ENDTRY.

    cl_salv_bs_lex=>export_from_result_data_table(
      EXPORTING
        is_format            = if_salv_bs_lex_format=>mc_format_xlsx
        ir_result_data_table =  cl_salv_ex_util=>factory_result_data_table(
            r_data           = lt_data
            t_fieldcatalog   = lt_fcat )
      IMPORTING
        er_result_file       = DATA(lv_xstring) ).

    result = cl_web_http_utility=>encode_x_base64( lv_xstring ).
    result = `data:application/vnd.openxmlformats-officedocument.spreadsheetml.sheet;base64,` && result.

  ENDMETHOD.

ENDCLASS.
```
:::

::: tip **Into a business object**
To create the uploaded rows in a RAP business object, with a preview and every refusal shown on its row, see [Excel Import into RAP](/tutorials/everyday/excel_import_rap).
:::

::: tip **ABAP Cloud**
The snippets above are not ABAP Cloud compatible. For ABAP Cloud, replace the code in `lcl_help` with the `XCO_CP_XLSX` APIs.
:::

## Export Popup

`z2ui5_cl_utk_pop_export` of the [ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit) exports an internal table. The user picks the columns, changes their headers, names the file and the sheet, and the browser downloads the `.xlsx`. A number becomes a number cell, a date a date cell:

```abap
IF client->check_on_event( `EXPORT` ).
  client->nav_app_call( z2ui5_cl_utk_pop_export=>factory(
      i_tab        = mt_order
      i_fields     = VALUE #( ( name = `ID`       label = `Order` )
                              ( name = `DELIVERY` label = `Delivery date` )
                              ( name = `PRICE` ) )
      i_file_name  = `orders.xlsx`
      i_sheet_name = `Orders` ) ).

ELSEIF client->check_on_nav_back( ).
  DATA(export) = CAST z2ui5_cl_utk_pop_export( client->get_app_prev( ) ).
  IF export->check_confirmed( ) = abap_true.
    client->message_toast_display( |{ export->result( )-rows } rows exported to { export->value_string( ) }| ).
  ENDIF.
ENDIF.
```

- Without `i_fields` every elementary component is offered, headed by the text of its data element.
- Without the dialog, static methods give the same workbook as an `xstring`: `z2ui5_cl_utk_pop_export=>xlsx_by_columns( tab = mt_order t_column = z2ui5_cl_utk_pop_export=>columns_by_tab( mt_order ) )`.
- The file is written by `z2ui5_cl_utk_util_xlsx`, an XLSX writer and reader in plain ABAP. It needs no abap2xlsx, XCO or SALV and runs on every release down to 7.02 and on ABAP Cloud (a renamed copy of `zabaputil_cl_util_util_xlsx` from [`abap-util/technical-api`](https://github.com/abap-util/technical-api)).
- The popup takes the screen: display the view of the app again when it returns. `check_on_navigated( )` is true on that roundtrip as well, so an `ELSEIF` below it is never reached. Keep the `check_on_nav_back( )` branch in an `IF` of its own, before the `IF` that displays the view.

## Import Popup

`z2ui5_cl_utk_pop_import` of the [ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit) imports an `.xlsx` or `.csv` file into an internal table. The popup:

1. lets the user pick the file
2. maps the columns to the fields by the header row; the user can correct the mapping
3. converts every cell to the type of its field and shows the rows with their state and messages
4. hands back the good rows

```abap
" mt_order - any standard table of a flat structure; only its line type is taken
IF client->check_on_event( `IMPORT` ).
  client->nav_app_call( z2ui5_cl_utk_pop_import=>factory(
      i_tab    = mt_order
      i_fields = VALUE #( ( name = `ID`       label = `Order`         mandatory = abap_true )
                          ( name = `DELIVERY` label = `Delivery date` )
                          ( name = `PRICE` ) ) ) ).

ELSEIF client->check_on_nav_back( ).
  DATA(import) = CAST z2ui5_cl_utk_pop_import( client->get_app_prev( ) ).
  IF import->check_confirmed( ) = abap_true.
    DATA(rows) = import->value( ).
    FIELD-SYMBOLS <rows> LIKE mt_order.
    ASSIGN rows->* TO <rows>.
    INSERT LINES OF <rows> INTO TABLE mt_order.
    DATA(messages) = import->messages( ).   " also of the rows left out
  ENDIF.
ENDIF.
```

- Without `i_fields` every elementary component of the line type is imported.
- The popup neither writes to the database nor checks an authorization: both are the app's job.
- Display the view again on the return, as described for the [Export Popup](#export-popup).
- For your own check per row, implement `z2ui5_if_utk_pop_import` and pass the class name as `i_check_class`.
- `i_all_or_nothing = abap_true` offers the import only while no row has an error.
- The [README of the add-on](https://github.com/abap2UI5-addons/ui-toolkit#import-a-spreadsheet) has the accepted date and number formats, and the same steps as static methods for a file the app already has.

## abap2xlsx
The open-source project [abap2xlsx](https://github.com/abap2xlsx/abap2xlsx) replaces the XLSX APIs of the system, which can change between releases. The example replaces `lcl_help` of the [download](#download); the handler also catches `zcx_excel`:
::: code-group

```abap
ELSEIF client->check_on_event( `DOWNLOAD` ).

  TRY.
      client->follow_up_action(
          val   = client->cs_event-download_b64_file
          t_arg = VALUE #( ( lcl_help=>xlsx_get_by_itab( lt_tab ) ) ( `test.xlsx` ) ) ).
    CATCH zcx_excel INTO DATA(x).
      client->message_box_display( x ).
  ENDTRY.
```

```abap [lcl_help]
CLASS lcl_help DEFINITION FINAL CREATE PUBLIC.

  PUBLIC SECTION.
    CLASS-METHODS xlsx_get_by_itab
      IMPORTING
        val           TYPE any
      RETURNING
        VALUE(result) TYPE string
      RAISING
        zcx_excel.

ENDCLASS.

CLASS lcl_help IMPLEMENTATION.
  METHOD xlsx_get_by_itab.

    DATA: lo_excel     TYPE REF TO zcl_excel,
          lo_writer    TYPE REF TO zif_excel_writer,
          lo_worksheet TYPE REF TO zcl_excel_worksheet.

    DATA: lt_field_catalog  TYPE zexcel_t_fieldcatalog,
          ls_table_settings TYPE zexcel_s_table_settings.

    " Creates active sheet
    CREATE OBJECT lo_excel.

    " Get active sheet
    lo_worksheet = lo_excel->get_active_worksheet( ).
    lo_worksheet->set_title( `Internal table` ).

    lt_field_catalog = zcl_excel_common=>get_fieldcatalog( ip_table = val ).
    ls_table_settings-table_style  = zcl_excel_table=>builtinstyle_medium5.
    lo_worksheet->bind_table( ip_table          = val
                              is_table_settings = ls_table_settings
                              it_field_catalog  = lt_field_catalog ).

    lo_worksheet->freeze_panes( ip_num_rows = 1 ).

    CREATE OBJECT lo_writer TYPE zcl_excel_writer_2007.
    DATA(lv_file) = lo_writer->write_file( lo_excel ).

    result = cl_web_http_utility=>encode_x_base64( lv_file ).
    result = `data:application/vnd.openxmlformats-officedocument.spreadsheetml.sheet;base64,` && result.

  ENDMETHOD.
ENDCLASS.
```
:::

## Export in the Browser
The `ExportSpreadsheet` control of the [custom-controls add-on](https://github.com/abap2UI5-addons/custom-controls) (builder class `z2ui5_cl_cci_spreadsheet`) is a button that writes a table's rows to an `.xlsx` in the browser, without a roundtrip. It uses `sap.ui.export.Spreadsheet`, which only SAPUI5 has: on OpenUI5 the button stays disabled.
