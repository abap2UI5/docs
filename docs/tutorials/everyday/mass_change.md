---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_029
description: Change many instances of a RAP business object at once - select the rows, describe the change once, preview old and new values, save with one MODIFY ENTITIES ... UPDATE and show each refusal on its row.
---
# Mass Change

Change many instances at once: the user selects the rows, says once what should
change, checks a preview and saves. The save goes through the RAP business
object, because a database `UPDATE` would skip its validations.

You need a RAP business object with `update`, on ABAP Platform 1909 or later,
or ABAP Cloud. The worked example is `Z2UI5_CL_SMPS_APP_029` in
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack) (package
`03`), on the travel business object `Z2UI5_R_SMPS_TRV`. The sample itself
needs ABAP Platform 2022 or later, or ABAP Cloud. To install it, see
[Getting the Sample](/tutorials/everyday/#getting-the-sample).

## The Shape of the App

| Step | What happens |
|---|---|
| **Select** | A table in `MultiSelect` mode; the selection travels back in a bound field of each row |
| **Preview** | The app computes the new values for every selected row and shows them next to the old ones. The business object is not touched |
| **Apply** | One `MODIFY ENTITIES ... UPDATE` for all previewed rows, then `COMMIT ENTITIES`. Every refusal goes back to its row |

For "move the begin date by 30 days", the preview shows `2026-12-01` above
`2026-11-01`, so a mistake is visible before it is saved.

## Step 1: Let the User Select Rows

Give the row structure a flag and bind the `selected` property of the
`ColumnListItem` to it. After the next roundtrip, the flag says which rows the
user selected:

```abap
DATA(table) = page->ele( `Table`
    )->a( n = `items` v = client->_bind( t_travels )
    )->a( n = `mode`  v = `MultiSelect` ).

table->ele( `items`
    )->ele( `ColumnListItem`
        )->a( n = `selected` v = `{SELKZ}`
```

The row structure also carries the new values and a status, so the preview
needs no second table: `new_begin_date`, `new_end_date`, `new_fee`, a `state`
for the color and a `status` text.

## Step 2: Describe the Change Once

The form above the table holds the change, not a value per row: a new fee,
and a number of days to move each date by. Convert it **before** looping over
the rows. A fee that is no number is then one message, not fifty:

```abap
DATA fee         TYPE z2ui5_t_smps_trv-booking_fee.
DATA begin_shift TYPE i.
DATA end_shift   TYPE i.

TRY.
    IF s_change-booking_fee IS NOT INITIAL.
      fee = s_change-booking_fee.
    ENDIF.
    begin_shift = s_change-begin_shift.
    end_shift = s_change-end_shift.
  CATCH cx_sy_conversion_error.
    client->message_box_display( text = `The fee must be a number, the shifts whole days` type = `error` ).
    RETURN.
ENDTRY.
```

An empty fee means "keep the value". Say so in the placeholder of the input.

Limit the shifts as well, in the sample to 3650 days in each direction. A very
large number of days leaves the calendar or overflows the integer.

## Step 3: Preview

For every selected row, compute the new values and write them into the row. An
`ObjectIdentifier` shows the new value as its title and the old one below it:

```abap
)->tag( `ObjectIdentifier`
    )->a( n = `title` v = `{NEW_BEGIN_DATE}`
    )->a( n = `text`  v = `{BEGIN_DATE}`
```

Apply saves what the preview shows. A later change of the form or the selection
counts only after the next Preview. The sample enables Apply only after a
preview.

## Step 4: Save All Rows at Once

Send every row in one statement. `t_update` holds the previewed values converted
back into the types of the business object. An UPDATE names its instances by
key, and every answer carries that key back:

```abap
MODIFY ENTITIES OF z2ui5_r_smps_trv
  ENTITY travel
    UPDATE FIELDS ( bookingfee begindate enddate )
    WITH VALUE #( FOR u IN t_update
                  ( travelid   = u-travel_id
                    bookingfee = u-booking_fee
                    begindate  = u-begin_date
                    enddate    = u-end_date ) )
  FAILED DATA(s_failed)
  REPORTED DATA(s_reported).
```

`UPDATE FIELDS` lists the fields that change. A field that is not listed keeps
its value.

Then `COMMIT ENTITIES RESPONSE OF` runs the validations. Both statements return
the refused keys in `FAILED` and their messages in `REPORTED` under the same
key:

```abap
LOOP AT s_failed_commit-travel INTO DATA(failed_commit).
  DATA(texts) = VALUE string_table( FOR r IN s_reported_commit-travel
                                    WHERE ( travelid = failed_commit-travelid AND %msg IS BOUND )
                                    ( r-%msg->if_message~get_text( ) ) ).
  " ... the texts go into the status of the row with this key
ENDLOOP.
```

A business object may refuse a row without a message. Write a text of your own
into the status then, as the sample does.

To see a refusal in the sample, move only the begin date by 30 days: some trips
then begin after their end date, and `validateDates` refuses them at the COMMIT.

## Step 5: After a Refusal

A COMMIT saves all rows or none. After a refusal:

1. Call `ROLLBACK ENTITIES`, so the changes leave the transactional buffer.
2. Mark the refused rows as errors and the others as "not saved".
3. Keep the preview on screen. The user deselects the refused rows or corrects
   the form, and presses Preview again.

If the rows are independent and the good ones should be saved anyway, use the
retry from [Excel Import into RAP](/tutorials/everyday/excel_import_rap#all-or-nothing-or-row-by-row).

## Limits and Variants

- **Many rows.** Several hundred rows per COMMIT are fine. For thousands,
  save in packages, and say in the status which package a row was in. A table
  without `growing` shows only its first 100 rows - see
  [More than 100 Rows](/cookbook/model/size_limit).
- **Only what the user may change.** With instance feature control,
  `GET PERMISSIONS` tells per row whether an update is allowed, so the preview
  can mark the others. Sample: `Z2UI5_CL_SMPS_APP_017` in package `12` of
  samples-stack, which needs ABAP Platform 2025 or ABAP Cloud.
- **A row someone else changed after the preview.** Apply overwrites it; the
  sample does not check. To refuse such a row, remember its `LastChangedAt`
  and compare it as in
  [Concurrent Editing](/tutorials/everyday/concurrent_editing).
- **Draft-enabled business objects.** A mass change usually goes to the
  active instances. If a row has an open draft, the business object refuses
  the update of the active one, and the message says so.

## Related

- [Tables](/cookbook/model/tables) - selection, columns and cells.
- [EML](/cookbook/eml_cds_sql/eml) - `MODIFY ... UPDATE` and the responses.
- [Excel Import into RAP](/tutorials/everyday/excel_import_rap) - the same pattern for
  rows that come from a file.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Mass Change with Preview — Several travels changed in one go - the new values are previewed next to the old ones, one MODIFY ENTITIES ... UPDATE saves them, and a refusal is shown on its row | [`Z2UI5_CL_SMPS_APP_029`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_029.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |

<!-- samples:end -->
