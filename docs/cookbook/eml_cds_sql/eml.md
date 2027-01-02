---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_001
  - z2ui5_cl_smps_app_002
  - z2ui5_cl_smps_app_003
  - z2ui5_cl_smps_app_004
  - z2ui5_cl_smps_app_005
description: Read, create and change RAP business objects with EML from an abap2UI5 app, outside the RAP framework - the explicit COMMIT ENTITIES, and how FAILED and REPORTED are surfaced to the user.
---
# EML

EML, the Entity Manipulation Language, is the ABAP syntax for working with RAP
business objects: `READ ENTITIES` reads them, `MODIFY ENTITIES` creates,
changes and deletes them, and `COMMIT ENTITIES` saves. An abap2UI5 app can
use all three in its event handlers.

Use EML when a RAP business object for your data exists: its validations
and determinations then run for your app as well. Without a business
object, read and write with [ABAP SQL](/cookbook/eml_cds_sql/abap_sql); no
example outside this chapter needs EML.

Two things differ from EML inside a RAP handler:

- **You commit yourself.** The app is not inside the RAP framework, so
  nothing is saved until the app calls `COMMIT ENTITIES`.
- **You show the messages yourself.** What the business object reports
  comes back in `FAILED` and `REPORTED`, and the app hands it to
  `client->message_box_display( )`. See [Failure Handling](#failure-handling).

The [working samples](#working-samples) need ABAP Platform 1909 or newer and bring their
own business object, so they run on a system without `I_SalesOrderTP`.

## Read and Modify {#eml-1}

### Read
`READ ENTITIES` fetches a sales order by its key and the view shows it in a UI5 table. A key that does not exist leaves the result empty and comes back in `FAILED`; it raises no exception:
<!-- playground: no Run button — EML needs a CDS entity and a behavior definition, which only a system has -->
```abap
CLASS zcl_sample_eml_read DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mt_salesorder TYPE TABLE FOR READ RESULT i_salesordertp\salesorder.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_eml_read IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      READ ENTITIES OF I_SalesOrderTP
        ENTITY SalesOrder
        ALL FIELDS WITH
        VALUE #( ( SalesOrder = `0000000001` ) )
        RESULT mt_salesorder.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->ele( `Table`
                      )->a( n = `items` v = client->_bind( mt_salesorder )

                      )->ele( `columns`
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `SalesOrder`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `SalesOrderType`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `SalesOrganization`
                          )->end(

                      )->end(

                      )->ele( `items`
                          )->ele( `ColumnListItem`
                              )->ele( `cells`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{SALESORDER}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{SALESORDERTYPE}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{SALESORGANIZATION}` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

### Modify
`MODIFY ENTITIES` creates a sales order. The `%cid` is a temporary ID of your choice; `MAPPED` returns the new instance under it. The call belongs in an event branch: in `main( )` without a condition it would run on every roundtrip.

```abap
ELSEIF client->check_on_event( `CREATE` ).

  MODIFY ENTITIES OF i_salesordertp
         ENTITY salesorder
         CREATE
         FIELDS ( salesordertype
                  salesorganization
                  distributionchannel
                  organizationdivision
                  soldtoparty )
         WITH VALUE #( ( %cid  = `0001`
                         %data = VALUE #(
              SalesOrderType       = `TA`
              SalesOrganization    = `1010`
              DistributionChannel  = `10`
              OrganizationDivision = `00`
              SoldToParty          = `0033500056` ) ) )
         MAPPED   DATA(ls_mapped)
         FAILED   DATA(ls_failed)
         REPORTED DATA(ls_reported).

  IF ls_failed IS NOT INITIAL.
    ROLLBACK ENTITIES.
    client->message_box_display( text = ls_reported
                                 type = `error` ).
    RETURN.
  ENDIF.

  COMMIT ENTITIES RESPONSE OF i_salesordertp
         FAILED   DATA(ls_save_failed)
         REPORTED DATA(ls_save_reported).

  IF ls_save_failed IS NOT INITIAL.
    ROLLBACK ENTITIES.
    client->message_box_display( text = ls_save_reported
                                 type = `error` ).
    RETURN.
  ENDIF.

  client->message_toast_display( `Sales order created` ).
```
Why the app commits itself, and which RAP restrictions do not apply to it, is on [RAP](/cookbook/eml_cds_sql/rap#using-rap-functionality-from-outside).

## Failure Handling

EML statements (`MODIFY ENTITIES`, `READ ENTITIES`, `COMMIT ENTITIES`) report problems in the structures `FAILED` (which entities failed) and `REPORTED` (the messages explaining why), not by raising exceptions: an unchecked `FAILED` looks like success while the data was never written.

What to handle:
- **Each `MODIFY`**: check `FAILED` before the commit.
- **The commit**: most validations run only at `COMMIT ENTITIES`, so a clean `MODIFY` can still be refused here. Check its `FAILED` too.
- **The buffer**: after any failure, call `ROLLBACK ENTITIES`. Otherwise the changes stay in the transactional buffer, and the next EML statement of the handler runs into them.
- **Exceptions**: they come from the ABAP around the statement, such as `cx_sy_conversion_no_number` when typed text goes into an amount field. A `TRY … CATCH` covers these. A locked instance is no exception; it comes back in `FAILED`.

The full pattern; `REPORTED` goes to the user as it is:

```abap
TRY.
    MODIFY ENTITIES OF z_i_invoice
      ENTITY invoice
      UPDATE FIELDS ( amount ) WITH VALUE #( ( %tky = ls_key amount = lv_amount ) )
      FAILED   DATA(failed)
      REPORTED DATA(reported).

    IF failed IS NOT INITIAL.
      ROLLBACK ENTITIES.
      client->message_box_display( text = reported
                                   type = `error` ).
      RETURN.
    ENDIF.

    COMMIT ENTITIES RESPONSE OF z_i_invoice
      FAILED   DATA(commit_failed)
      REPORTED DATA(commit_reported).

    IF commit_failed IS NOT INITIAL.
      ROLLBACK ENTITIES.
      client->message_box_display( text = commit_reported
                                   type = `error` ).
      RETURN.
    ENDIF.

  CATCH cx_root INTO DATA(lx).
    ROLLBACK ENTITIES.
    client->message_box_display( lx ).
ENDTRY.
```

- `message_box_display( )` takes the RAP response structure as it is: it recognizes the `%msg` references in every entity's `REPORTED` table, reads their texts and shows one box typed by the most severe message, `error` before `warning`.
- Check `FAILED`, not `REPORTED`, to decide whether the call failed: a failure can come back without a single message.
- ``type = `error` `` is for that case. The messages bring their own type, so it is not read when there are any; over an empty `REPORTED` it shows the standard text *The operation failed, no further details available*, where the box would otherwise not open at all.
- An exception object works the same way — the box reads the text out of it.
- For an exception you do *not* catch, see [Errors and Exceptions](/cookbook/event_navigation/exception).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Read a Travel — reads one instance by its key - a missing key comes back in FAILED, not as an exception | [`Z2UI5_CL_SMPS_APP_001`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_001.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |
| Create a Travel — MODIFY ... CREATE, key from MAPPED | [`Z2UI5_CL_SMPS_APP_002`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_002.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |
| Update a Travel — changes single fields of one instance - UPDATE FIELDS names what may be touched | [`Z2UI5_CL_SMPS_APP_003`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_003.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |
| Delete a Travel — deletes one instance - MODIFY ... DELETE FROM | [`Z2UI5_CL_SMPS_APP_004`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_004.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |
| Manage Travels, the Complete App — 01-04 plus EXECUTE and COMMIT ENTITIES RESPONSE OF | [`Z2UI5_CL_SMPS_APP_005`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_005.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |

<!-- samples:end -->
