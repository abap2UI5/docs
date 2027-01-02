---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_030
description: An approval worklist on a RAP business object - the open items, several selected and accepted or rejected with one EXECUTE of the business object's action, and the list shrinking as decisions are made.
---
# Approval Worklist

A worklist is the screen for decisions: accept travel requests, release
purchase orders, confirm time sheets. It shows only what is waiting and lets
the user decide one item or many at once.

You need a RAP business object with an action per decision, on ABAP Platform
1909 or later, or ABAP Cloud. The worked example is `Z2UI5_CL_SMPS_APP_030` in
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack) (package
`03`). Its travel business object `Z2UI5_R_SMPS_TRV` has the actions
`acceptTravel` and `rejectTravel`, which set the status. The sample itself
needs ABAP Platform 2022 or later, or ABAP Cloud. To install it, see
[Getting the Sample](/tutorials/everyday/#getting-the-sample).

## The Shape of the App

| Part | What it does |
|---|---|
| **The list** | The open travels only, earliest begin date first. A `SegmentedButton` switches to the decided ones |
| **The decision** | Accept and Reject in the table's toolbar, for every selected row at once |
| **The action** | One `EXECUTE` of the business object's action for all selected keys, then `COMMIT ENTITIES` |
| **After** | A fresh read; the decided rows are gone from the list |

## Step 1: Show What Is Waiting

Filter in the `SELECT`, not on the screen, or the app reads every travel ever
decided:

```abap
TYPES ty_r_status TYPE RANGE OF z2ui5_t_smps_trv-overall_status.
DATA(t_status) = VALUE ty_r_status( ( sign   = `I`
                                      option = COND #( WHEN filter = `OPEN` THEN `EQ` ELSE `NE` )
                                      low    = z2ui5_cl_smps_context=>cs_status-open ) ).

SELECT FROM z2ui5_r_smps_trv
  FIELDS TravelId, CustomerId, BeginDate, EndDate, TotalPrice, CurrencyCode, Description, OverallStatus
  WHERE OverallStatus IN @t_status
  ORDER BY BeginDate, TravelId
  INTO TABLE @DATA(t_result) UP TO 100 ROWS.
```

Sort by what makes an item urgent - here the begin date of the trip.

## Step 2: Offer the Decision Where It Applies

The table is in `MultiSelect` mode, and the two buttons are visible, only while
the list shows open travels:

```abap
DATA(table) = page->ele( `Table`
    )->a( n = `items` v = client->_bind( t_travels )
    )->a( n = `mode`  v = COND #( WHEN filter = `OPEN` THEN `MultiSelect` ELSE `None` ) ).
```

`COND` runs when the view is built, so call `view_display( )` again after
the user switched the filter; the changed data alone does not change the
mode. The button types `Accept` and `Reject` color the two buttons green and
red.

Each row has a flag, bound with `` )->a( n = `selected` v = `{SELKZ}` `` on the
`ColumnListItem`. After the roundtrip it says which rows the user selected:

```abap
DATA(t_keys) = VALUE string_table( FOR t IN t_travels WHERE ( selkz = abap_true ) ( t-travel_id ) ).
```

When `t_keys` is empty, tell the user to select a row, and stop.

## Step 3: Call the Action

Call the action by key, for all selected instances at once. The app cannot
write `OverallStatus` itself: the behavior definition declares it `readonly`.

```abap
MODIFY ENTITIES OF z2ui5_r_smps_trv
  ENTITY travel
    EXECUTE acceptTravel FROM VALUE #( FOR k IN t_keys ( travelid = k ) )
  RESULT DATA(t_result)
  FAILED DATA(s_failed)
  REPORTED DATA(s_reported).
```

- **One statement per action.** With the action name in the statement, the
  compiler checks that the action exists and that its parameter fits.
- **The result.** The action is declared with `result [1] $self`, so `RESULT`
  hands back the changed instances. Take the new status for the confirmation
  from `%param`.
- **The save.** `COMMIT ENTITIES RESPONSE OF` follows, after the check in
  Step 4. When either statement fills `FAILED`, call `ROLLBACK ENTITIES` and
  show the messages of `REPORTED` in a message box. A travel somebody deleted in
  the meantime has no message; show `FAILED` then
  ([Failure Handling](/cookbook/eml_cds_sql/eml#failure-handling)).
- **All or nothing.** One decision for twenty travels is one transaction: if
  the business object refuses one of them, none is decided.

## Step 4: Check That It Is Still Open

The list may be minutes old. The actions of the sample set the status whatever
it was, so accepting a travel that someone else has just rejected would
overwrite that decision. Check between the `EXECUTE` and the `COMMIT`, with a
`SELECT`:

```abap
DATA(t_ids) = VALUE ty_r_travel_id( FOR k IN t_keys ( sign = `I` option = `EQ` low = k ) ).
SELECT FROM z2ui5_r_smps_trv
  FIELDS TravelId, OverallStatus
  WHERE TravelId IN @t_ids
  ORDER BY TravelId
  INTO TABLE @DATA(t_saved).

LOOP AT t_saved TRANSPORTING NO FIELDS WHERE overallstatus <> z2ui5_cl_smps_context=>cs_status-open.
  ROLLBACK ENTITIES.
  " ... read the list again and tell the user which travels were decided already
  RETURN.
ENDLOOP.
```

`ty_r_travel_id` is a range of the key field. The `EXECUTE` has taken the lock,
so nobody can decide in between, and its own change is still in the
transactional buffer, so the `SELECT` sees the last saved status.

In your own business object, let the action refuse an instance that is no longer
open. Every caller then gets the check, not only this app.

## Step 5: Read Again

After the save, run the `SELECT` again instead of removing rows from the
table. The list then also reflects decisions someone else made in the
meantime.

## Variants

- **A reason for a rejection.** The business object declares the action's
  parameter with an abstract entity; the app asks for it in a popup and passes
  it as `%param`. Sample: `Z2UI5_CL_SMPS_APP_018` in package `12`.
- **Only what the user may decide.** With instance feature control, the
  business object says per item whether the action is enabled. Ask it with
  `GET PERMISSIONS` before you offer the buttons. Sample:
  `Z2UI5_CL_SMPS_APP_017` in package `12`.
- **One item at a time.** Put the buttons on a detail page and navigate back to
  the list after each decision - see
  [Navigating Between Apps](/cookbook/event_navigation/navigation/inner_app).
- **Workflow items instead of actions.** For work items of SAP Business
  Workflow (`SBWP` in SAP GUI), the
  [basis tools add-on](https://github.com/abap2UI5-addons/app-basis-tools)
  has the Approval Inbox (`?app_start=z2ui5_cl_asc_app_inbox`), for Standard
  ABAP only. It shows your own work items with description, container and
  attached objects, to decide, complete, reserve, put back and forward. For a
  worklist of your own, the utility class of
  [technical-api](https://github.com/abap-util/technical-api) reads and
  decides work items (`wf_get_worklist`, `wf_get_detail`, `wf_decide`).
- **In the launchpad.** The number of open items can be the KPI of the
  worklist's tile - see [Launchpad](/configuration/launchpad).

Package `12` of samples-stack needs ABAP Platform 2025 or ABAP Cloud.

## Related

- [Tables](/cookbook/model/tables) - selection and toolbars.
- [EML](/cookbook/eml_cds_sql/eml) - `EXECUTE` and the responses.
- [Message](/cookbook/translation_messages/message) - toasts and message
  boxes.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Approval Worklist — An approval worklist - the open travels, several selected and accepted or rejected with one EXECUTE, the list shrinking as they are decided | [`Z2UI5_CL_SMPS_APP_030`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_030.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |

<!-- samples:end -->
