---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_028
description: Import an Excel file into a RAP business object - upload with the FileUploader, read with XCO XLSX, check and preview every row. Then create all rows with one MODIFY ENTITIES and show each refusal on the row it belongs to.
---
# Excel Import into RAP

Import the rows of an `.xlsx` file into a RAP business object, so its
validations and determinations run for every row. The import is one abap2UI5
app, without an OData service; the business object stays as it is.

You need a RAP business object and the XCO XLSX library (ABAP Cloud, or
on-premise 2023 and later). The finished app is `Z2UI5_CL_SMPS_APP_028` in
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack) (package
`13`). It imports travels into the business object `Z2UI5_R_SMPS_TRV` of
package `03`, which the branch `13-excel-email` brings along; the snippets
below are taken from it. To install it, see
[Getting the Sample](/tutorials/everyday/#getting-the-sample).

## The Shape of the App

Three steps in two roundtrips - the preview is the answer to the upload:

| Step | What happens | The business object |
|---|---|---|
| **Upload** | The file arrives, XCO reads the first worksheet, every cell is converted into the type of its field | not touched |
| **Preview** | The table shows every row with a status: ready, or what is wrong with it | not touched |
| **Import** | One `MODIFY ENTITIES` creates all ready rows, `COMMIT ENTITIES` saves them, every answer goes back to its row | does all the deciding |

The preview shows a wrong date format or a wrong column before anything is
created. It checks only what the app can check on its own; the business object
decides at the import.

## Step 1: Bring the File to the Backend

The `z2ui5:FileUploader` custom control reads the file in the browser and
sends it with the next roundtrip as a base64 data URL:

```abap
page->tag( n = `FileUploader` ns = `z2ui5`
    )->a( n = `fileType` v = `xlsx`
    )->a( n = `upload`   v = client->_event( `UPLOAD` )
    )->a( n = `path`     v = client->_bind( file_name )
    )->a( n = `value`    v = client->_bind( file ) ).
```

Everything after the comma is the file. Decode it, and clear the attribute
right away. Otherwise the file stays in the app draft and is written again with
every roundtrip.

```abap
DATA(xlsx) = cl_web_http_utility=>decode_x_base64( substring_after( val = file sub = `,` ) ).
CLEAR file.
```

The view has to declare the namespace, `xmlns:z2ui5="z2ui5.cc"`;
[Upload, Download](/cookbook/device_capabilities/upload_download) has every
property of the control.

## Step 2: Read the Worksheet

XCO maps a range of cells onto an internal table. With the string value
transformation every cell arrives as text, so one row type serves any sheet:

```abap
DATA(worksheet) = xco_cp_xlsx=>document->for_file_content( xlsx
    )->read_access( )->get_workbook( )->worksheet->at_position( 1 ).

DATA(pattern) = xco_cp_xlsx_selection=>pattern_builder->simple_from_to(
    )->from_column( xco_cp_xlsx=>coordinate->for_alphabetic_value( `A` )
    )->to_column( xco_cp_xlsx=>coordinate->for_alphabetic_value( `F` )
    )->from_row( xco_cp_xlsx=>coordinate->for_numeric_value( 1 )
    )->get_pattern( ).

worksheet->select( pattern )->row_stream(
    )->operation->write_to( REF #( t_cells )
    )->set_value_transformation( xco_cp_xlsx_read_access=>value_transformation->string_value
    )->execute( ).
```

`t_cells` is a table with one string component per column, `a` to `f`. A file
that is no `.xlsx`, or a damaged one, raises an exception here. The sample
catches `cx_root` and shows its text. On a release without XCO, the
[Spreadsheet](/cookbook/device_capabilities/spreadsheet) chapter shows the
same step with `cl_fdt_xl_spreadsheet`.

## Step 3: Convert and Check Every Row

Row 1 is the header. For every row below it, skip an empty row, convert each
cell into the type of its field, and collect what does not fit:

- **Numbers with leading zeros** - an ID column formatted as a number arrives
  as `70001`, not `070001`. Check the digits, and let the assignment to the
  `NUMC` field add the zeros.
- **Dates** - a date cell is stored as the number of days since 1899-12-30, a
  cell formatted as text arrives as it was typed. Accept both, and turn the
  first into a date with `CONV d( '18991230' ) + days`, assigned to a field of
  type `d` - declared inline, the result is a number. A date such as
  2026-02-30 has the right shape and is still invalid; it converts to the day
  number 0, which is the test for it.
- **Amounts** - assign the text to the amount field inside `TRY` and catch
  `cx_sy_conversion_error`, so `20,00` becomes a message on the row and not a
  dump.
- **Short texts** - an assignment to a shorter field cuts the text without a
  word. Check the length first, here five characters for the currency.

Do **not** repeat the checks of the business object: here, that a customer is
given and that the end date is not before the begin date.

The row type of the preview carries the cells as text, a `state` and a `status`
text. Write a converted date back as `2026-12-01`: nobody can check a cell that
says `46357`. A cell that could not be converted keeps what the file says. The
state is a `sap.ui.core.ValueState` name, so an
`ObjectStatus` shows it in the right color:

```abap
)->tag( `ObjectStatus`
    )->a( n = `text`  v = `{STATUS}`
    )->a( n = `state` v = `{STATE}`
```

## Step 4: Create All Rows at Once

Send every ready row in one `MODIFY ENTITIES`. You choose the `%cid`; build it
from the Excel row number, so every answer leads back to its row:

```abap
MODIFY ENTITIES OF z2ui5_r_smps_trv
  ENTITY travel
    CREATE FIELDS ( agencyid customerid begindate enddate bookingfee currencycode description )
    WITH VALUE #( FOR t IN t_travel
                  ( %cid         = |ROW_{ t-row }|
                    agencyid     = t-agency_id
                    customerid   = t-customer_id
                    begindate    = t-begin_date
                    enddate      = t-end_date
                    bookingfee   = t-booking_fee
                    currencycode = t-currency
                    description  = |{ file_name }, row { t-row }| ) )
  MAPPED DATA(s_mapped)
  FAILED DATA(s_failed)
  REPORTED DATA(s_reported).
```

A refusal of the CREATE itself, such as a missing authorization, carries the
`%cid` in `FAILED` and its messages in `REPORTED`:

```abap
LOOP AT s_failed-travel INTO DATA(failed).
  row = substring_after( val = failed-%cid sub = `ROW_` ).
  texts = VALUE #( FOR r IN s_reported-travel WHERE ( %cid = failed-%cid AND %msg IS BOUND )
                   ( r-%msg->if_message~get_text( ) ) ).
  " ... the texts go into the status of that row
ENDLOOP.
```

## Step 5: Save, and Map the Answers Back

Validations run at `COMMIT ENTITIES`, so a CREATE without errors can still be
refused here:

```abap
COMMIT ENTITIES RESPONSE OF z2ui5_r_smps_trv
  FAILED DATA(s_failed_commit)
  REPORTED DATA(s_reported_commit).
```

The answers of the save carry the key, not the `%cid`. `MAPPED` from the
CREATE has both, so it translates one into the other:

```abap
LOOP AT s_failed_commit-travel INTO DATA(failed_commit).
  DATA(mapped) = VALUE #( s_mapped-travel[ travelid = failed_commit-travelid ] OPTIONAL ).
  row = substring_after( val = mapped-%cid sub = `ROW_` ).
  " ... the messages of s_reported_commit with the same key go to that row
ENDLOOP.
```

The travel business object uses early numbering, so the key exists from the
CREATE on. With late numbering the final key only exists after the save; map by
the preliminary `%pid` there, which `MAPPED` carries next to the `%cid`.

After a refused CREATE or save, call `ROLLBACK ENTITIES`. Otherwise the
instances stay in the transactional buffer, and the next EML statement runs
into them.

## All or Nothing, or Row by Row

A COMMIT saves everything or nothing: one refused row, and none of the others
is saved either.

- **All or nothing** fits rows that belong together: the lines of one price
  list, the positions of one order. The user fixes the file and uploads it
  again. The sample marks the refused rows as errors and the others as "not
  saved". It does not start the import while a row has an error from Step 3.
- **Row by row** fits rows that stand alone, like the travels here. The sample
  offers it as *Skip refused rows*: it leaves out the rows with an error, and
  after a refused save it rolls back, drops the refused rows and runs the same
  CREATE once more with the rest.

Rows that already have a key are left out of the next import, so pressing
Import twice does not create them twice.

In the closing message, count every row without a key, not only the refused
ones. Without *Skip refused rows*, one refusal keeps the good rows out as well.

## Limits and Variants

- **File size.** The file travels base64-encoded in one roundtrip, about a third
  larger than the file. A few thousand rows are no problem. For files the ICF
  request limit refuses, upload in parts or let a background job do the import
  ([Performance](/configuration/performance#work-that-outlasts-a-roundtrip)).
- **More than 100 rows in the preview.** A table without `growing` shows only
  its first 100 rows, so refused rows below them stay hidden. Set `growing`, as
  the sample does - see [More than 100 Rows](/cookbook/model/size_limit).
- **Upload and preview as a popup.** The popup `z2ui5_cl_utk_pop_import` of
  the [ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit) does
  Steps 1 to 3 for any internal table, with an `.xlsx` or a `.csv` file. It
  hands back the good rows and writes nothing; Steps 4 and 5 stay in your app.
  The call is on
  [Spreadsheet](/cookbook/device_capabilities/spreadsheet#import-popup).
- **Many rows.** For tens of thousands of rows, create in packages of a few
  hundred per COMMIT. One refused row then refuses only its own package.
- **Draft instead of active.** If the business object is draft-enabled, create
  the instances with `%is_draft = if_abap_behv=>mk-on` and let the user check
  and activate them in the app that already edits that business object. See
  [Draft Handling](/cookbook/eml_cds_sql/draft_handling).
- **A template for the user.** Offer a sheet with the expected columns as a
  download. The sample's *Download Example File* does that, with one row the
  business object refuses on purpose.
- **A file inside the business object.** To store the file itself and not its
  rows, see [File Attachments](/tutorials/everyday/file_attachments).

## Related

- [Upload, Download](/cookbook/device_capabilities/upload_download) - the
  FileUploader and the download action.
- [Spreadsheet](/cookbook/device_capabilities/spreadsheet) - XLSX in and out
  without RAP.
- [EML](/cookbook/eml_cds_sql/eml) and [RAP](/cookbook/eml_cds_sql/rap) - the
  statements one by one.
- [Message](/cookbook/translation_messages/message) - message boxes, toasts
  and message lists.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Excel — Import Travels into a RAP Business Object — An .xlsx file of travels checked row by row and created in the RAP business object with one MODIFY ENTITIES - every refusal lands on the row it belongs to | [`Z2UI5_CL_SMPS_APP_028`](https://github.com/abap2UI5/samples-stack/blob/main/src/13/z2ui5_cl_smps_app_028.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `13-excel-email` |

<!-- samples:end -->
