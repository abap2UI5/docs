---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_032
description: Two users edit the same RAP instance - optimistic locking in a stateless abap2UI5 app, with LastChangedAt remembered on read and compared after the UPDATE has taken the business object's lock.
---
# Concurrent Editing

Refuse a save when someone else changed the record after the user opened it.
Without this check, the second of two users writes back the old values from
their screen, and the first user's change is lost without a message.

A lock set when the popup opens does not help: an abap2UI5 app holds no session
between two roundtrips, unless it is
[stateful](/cookbook/expert_more/statefulness), so the lock is gone before the
user types. Instead, remember the version of the data when reading, and
compare it when saving.

You need a RAP business object with an ETag field, on ABAP Platform 1909 or
later, or ABAP Cloud. The worked example is `Z2UI5_CL_SMPS_APP_032` in
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack) (package
`03`), on the travel business object `Z2UI5_R_SMPS_TRV`. Its edit popup has a
*Change by Someone Else* button that plays the second user. The sample itself
needs ABAP Platform 2022 or later, or ABAP Cloud. To install it, see
[Getting the Sample](/tutorials/everyday/#getting-the-sample).

## The Version of an Instance

The version is the ETag field of the business object. The behavior definition
of the travel names it:

```abap
define behavior for z2ui5_r_smps_trv alias Travel
...
etag master LastChangedAt
```

`LastChangedAt` carries the annotation
`@Semantics.systemDateTime.localInstanceLastChangedAt`, so the managed
runtime sets it on every save through the business object, whichever program
saves. An `UPDATE` on the database table bypasses it and goes unnoticed.

A Fiori elements app compares the field through the OData ETag. An app that
uses EML compares it itself.

## Step 1: Remember the Version When Reading

Read the instance fresh when the user opens it, not from the list on the
screen, and keep `LastChangedAt` with the values the user is about to edit:

```abap
READ ENTITIES OF z2ui5_r_smps_trv
  ENTITY travel
    FIELDS ( bookingfee currencycode description lastchangedat )
    WITH VALUE #( ( travelid = travel_id ) )
  RESULT DATA(t_result)
  FAILED DATA(s_failed).

IF t_result IS INITIAL.         " deleted in the meantime
  " ... tell the user
  RETURN.
ENDIF.

s_edit = VALUE #( ...
                  last_changed_at = t_result[ 1 ]-lastchangedat ).
```

Type `last_changed_at` like the field, `timestampl` here: a `timestamp` loses
the fraction and no longer compares equal. Keep it in an attribute of the app
class; it does not have to be bound.

## Step 2: Lock, Then Check, Then Save

The order of the three statements matters:

```abap
" 1. the UPDATE - the managed runtime takes the lock of the instance here
MODIFY ENTITIES OF z2ui5_r_smps_trv
  ENTITY travel
    UPDATE FIELDS ( bookingfee currencycode description )
    WITH VALUE #( ( travelid = travel_id ... ) )
  FAILED DATA(s_failed)
  REPORTED DATA(s_reported).

IF s_failed-travel IS NOT INITIAL.   " locked by a save right now, or deleted
  ROLLBACK ENTITIES.
  client->message_box_display( text = s_reported-travel type = `error` ).
  RETURN.
ENDIF.

" 2. the check - against the database, where this change is not written yet
SELECT SINGLE FROM z2ui5_r_smps_trv
  FIELDS LastChangedAt
  WHERE TravelId = @travel_id
  INTO @DATA(current).

IF sy-subrc <> 0 OR current <> s_edit-last_changed_at.
  ROLLBACK ENTITIES.            " drops the change and releases the lock
  " ... tell the user, read the current state
  RETURN.
ENDIF.

" 3. the save
COMMIT ENTITIES RESPONSE OF z2ui5_r_smps_trv
  FAILED DATA(s_failed_commit)
  REPORTED DATA(s_reported_commit).
```

When the COMMIT is refused, also call `ROLLBACK ENTITIES` and show the
messages of `s_reported_commit`. An UPDATE of a deleted travel fails without a
message: when `s_reported` is empty, hand `s_failed-travel` to the message box,
which then names the cause.

Why this order:

- **The UPDATE takes the lock.** The travel is its own lock master, so the
  runtime locks the instance until the COMMIT or the ROLLBACK. If somebody else
  is saving the same travel at this moment, the UPDATE fails with a message in
  `REPORTED`.
- **The check uses `SELECT`, not `READ ENTITIES`.** The UPDATE stays in the
  transactional buffer until the COMMIT, so the `SELECT` still sees the last
  saved version. `READ ENTITIES` would read the buffer, where the change is
  already applied.
- **The check comes after the UPDATE.** From there to the COMMIT the lock is
  held. A check before the UPDATE leaves a gap in which another save slips
  through.

## Step 3: Tell the User

Say what happened and what to do next, close the popup and show the current
data, so the next attempt starts from what is saved:

```abap
client->popup_destroy( ).
data_read( ).
client->message_box_display( text = |Travel { s_edit-travel_id } was changed by someone else after you opened it. | &&
                                    `Your change was not saved - open the travel again to see the current values.`
                             type = `warning` ).
```

Do not offer "save anyway": it overwrites a change the user has not seen.

## When Another Strategy Fits Better

| Situation | Strategy |
|---|---|
| Many users, short edits, conflicts are rare | This one: no lock while typing, a check at save |
| The user must see "locked by X" when opening | A soft lock, or a stateful session with an enqueue - both in [Lock](/cookbook/expert_more/lock) |
| Long edits that may be interrupted, a draft-enabled business object | RAP drafts: the draft holds an exclusive lock and survives the session - see [Draft Handling](/cookbook/eml_cds_sql/draft_handling) |
| No business object, a plain table | The same check on a timestamp column of the table - [Lock](/cookbook/expert_more/lock#_3-optimistic-check) |

[Lock](/cookbook/expert_more/lock) compares eight strategies. This guide is its
"combined" strategy; the RAP business object brings the lock and the version.

## Related

- [Statefulness](/cookbook/expert_more/statefulness) - what survives a
  roundtrip.
- [EML](/cookbook/eml_cds_sql/eml) - `READ ENTITIES`, `MODIFY ENTITIES` and
  the responses.
- [Popup](/cookbook/popup_popover/popup) - the edit dialog.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Edit with Conflict Check — Edit a travel without a stateful session - the app remembers LastChangedAt when it reads, and Save refuses the change if someone else saved the travel in between | [`Z2UI5_CL_SMPS_APP_032`](https://github.com/abap2UI5/samples-stack/blob/main/src/03/z2ui5_cl_smps_app_032.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `03-rap` |

<!-- samples:end -->
