---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_031
description: The everyday report - a selection turned into range tables, one SELECT on a CDS view entity and a result table with a total per currency. The rows on the screen are exported as an Excel file with XCO.
---
# Report and Export

Build a report - selection fields, a result table, totals and an Excel
download - as one class. It replaces a selection screen with an ALV; the
selection logic stays the same.

The export needs the XCO XLSX library (ABAP Cloud, or on-premise 2023 and
later); the rest does not. The worked example is `Z2UI5_CL_SMPS_APP_031` in
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack) (package
`13`), a report on the travels of `Z2UI5_R_SMPS_TRV`. To install it, see
[Getting the Sample](/tutorials/everyday/#getting-the-sample).

## The Shape of the App

| Part | What it is |
|---|---|
| **Selection** | A `SimpleForm`: agency, customer, a window for the begin date, a row limit. Enter in agency or customer searches, as the Search button does |
| **Result** | A table, with the number of rows and the total per currency in its toolbar |
| **Export** | A button that writes the rows of the result into an `.xlsx` file and downloads it |

The sample runs the report once on start, with an empty selection.

## Step 1: The Selection as Range Tables

Bind each field of the form to a component of one structure. When the search
runs, turn each field into a range table. An empty field gives an empty range,
which selects everything, as on a selection screen:

```abap
TYPES ty_r_agency TYPE RANGE OF z2ui5_t_smps_trv-agency_id.
DATA(t_agency) = VALUE ty_r_agency( ).
IF s_selection-agency_id IS NOT INITIAL.
  t_agency = VALUE #( ( sign = `I` option = `EQ` low = s_selection-agency_id ) ).
ENDIF.
```

A date window is a `BT` when both ends are given, a `GE` or `LE` when only one
is. Two `DatePicker` controls with `valueFormat` `yyyyMMdd`, bound to `string`
components, deliver the dates in the internal format, so they go into the
range unchanged. A text the `DatePicker` cannot read arrives as it was typed.

Check what the user typed before the `SELECT`, for example that a key contains
digits only, and no more of them than the field holds. A letter in a `NUMC`
field raises no error: the value becomes zeros, and the report finds nothing. A
digit too many is cut off on the left, and the report shows another agency.

Check the dates as well: eight digits, and a date that exists. `20260230` has
the right shape and converts to the day number 0. A window whose end is before
its begin is a mistake to report, not an empty result.

## Step 2: One SELECT

Read from the CDS view entity, not from the table, to get its associations,
calculated fields and access control:

```abap
SELECT FROM z2ui5_r_smps_trv
  FIELDS TravelId, AgencyId, CustomerId, BeginDate, EndDate, TotalPrice, CurrencyCode, OverallStatus
  WHERE AgencyId   IN @t_agency
    AND CustomerId IN @t_customer
    AND BeginDate  IN @t_begin
  ORDER BY BeginDate, TravelId
  INTO TABLE @DATA(t_result) UP TO @max_rows ROWS.
```

When the result reaches the row limit, say so in the toolbar ("the first 200 -
narrow the selection"). `UP TO 0 ROWS` means no limit at all, so replace an
empty or negative value with a default before the `SELECT`.

## Step 3: Show the Result

The table's row type holds strings formatted for the screen: keys with
`ALPHA = OUT`, dates with `DATE = ISO`. The total is calculated from the
typed result of the `SELECT`, not from those strings, and once per currency:

```abap
TYPES:
  BEGIN OF ty_s_total,
    currency TYPE z2ui5_t_smps_trv-currency_code,
    amount   TYPE z2ui5_t_smps_trv-total_price,
  END OF ty_s_total.
DATA t_total TYPE SORTED TABLE OF ty_s_total WITH UNIQUE KEY currency.

LOOP AT t_result INTO DATA(result).
  DATA(total) = VALUE ty_s_total( currency = result-currencycode amount = result-totalprice ).
  COLLECT total INTO t_total.
ENDLOOP.
```

Set `growing` on the table when the row limit is above 100, as the sample does.
Without it, the
table shows only its first 100 rows, while the total and the export cover all of
them - see [More than 100 Rows](/cookbook/model/size_limit).

## Step 4: Export What the User Sees

Write the rows of the bound table into the file, not the result of a second
`SELECT`. The file then shows what the user looked at, even if somebody
changed the data in between:

```abap
" the first row carries the column headers
DATA(t_cells) = VALUE z2ui5_cl_smps_xlsx=>ty_t_row( ( a = `Travel` b = `Customer` ... f = `Status` ) ).
LOOP AT t_travels INTO DATA(travel).
  APPEND VALUE #( a = travel-travel_id
                  b = travel-customer_id
                  ...
                  f = travel-status ) TO t_cells.
ENDLOOP.

DATA(xlsx) = z2ui5_cl_smps_xlsx=>write( t_cells ).

client->follow_up_action(
    val   = client->cs_event-download_b64_file
    t_arg = VALUE #( ( |data:{ z2ui5_cl_smps_xlsx=>mime_type };base64,{ cl_web_http_utility=>encode_x_base64( xlsx ) }| )
                     ( |travels_{ cl_abap_context_info=>get_system_date( ) }.xlsx| ) ) ).
```

`z2ui5_cl_smps_xlsx` is a small helper of the samples around the XCO XLSX
library, for six string columns, A to F; copy it and extend the row type for
more. [Spreadsheet](/cookbook/device_capabilities/spreadsheet) shows the
same export with the on-premise APIs and with abap2xlsx.

## Variants

- **Export in the browser.** The browser can write a table on the screen
  into a file itself, without a roundtrip - see
  [Spreadsheet](/cookbook/device_capabilities/spreadsheet#export-in-the-browser).
  Use the backend export when the file needs more than the screen shows, or
  must look the same for everybody.
- **Value help for the fields.** See
  [Value Help](/cookbook/expert_more/value_help).
- **Multiple values per field.** A
  [`MultiInput`](/cookbook/expert_more/value_help#several-values-multiinput)
  holds one token per value. A token is plain text, so the app decides what a
  range looks like, here `70001...70003`:

  ```abap
  LOOP AT t_token INTO DATA(token).
    SPLIT token-text AT `...` INTO DATA(low) DATA(high).
    INSERT VALUE #( sign   = `I`
                    option = COND #( WHEN high IS INITIAL THEN `EQ` ELSE `BT` )
                    low    = low
                    high   = high ) INTO TABLE t_agency.
  ENDLOOP.
  ```

- **Variants and filter bars.** For many fields, a `FilterBar` with variant
  management saves the user's selections. Package `02` of samples-stack shows
  the classic FilterBar, `Z2UI5_CL_SMPS_APP_493`.
- **Large results.** For tens of thousands of rows, use paging or an
  aggregation in the `SELECT`, not a longer table.

## Related

- [Tables](/cookbook/model/tables) - columns, cells and toolbars.
- [ABAP SQL](/cookbook/eml_cds_sql/abap_sql) and [CDS](/cookbook/eml_cds_sql/cds) -
  reading the data.
- [Upload, Download](/cookbook/device_capabilities/upload_download) - the
  download action.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Excel — Report with Selection and Export — A report as it is written every day - a selection with ranges, the result in a table with a total, and the same rows exported as .xlsx with XCO | [`Z2UI5_CL_SMPS_APP_031`](https://github.com/abap2UI5/samples-stack/blob/main/src/13/z2ui5_cl_smps_app_031.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `13-excel-email` |

<!-- samples:end -->
