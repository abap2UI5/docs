---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_485
  - z2ui5_cl_smps_app_490
description: Eight ways to keep two users from overwriting each other in a stateless app - from no lock and an enqueue at save to an optimistic check, a stateful session and RAP drafts.
---
# Lock

In SAP GUI, a transaction like `VA02` calls `ENQUEUE_EVVBAKE` and the lock lives as long as the dialog session. In abap2UI5 each roundtrip is a fresh ABAP session by default, so a lock set in one roundtrip is gone by the next. A locking strategy answers two questions:

| Phase | Question |
|---|---|
| **Edit** | What happens while the user is thinking and typing? |
| **Save** | What happens the moment they hit save? |

The examples use the sales order header table `VBAK` and its standard enqueue object `EVVBAKE`; the patterns apply to any table. Sections 1 to 6 end with a link to the full class on [Lock: Full Source](/cookbook/expert_more/lock_sources). Patterns 7 and 8 link the RAP draft chapter and the add-on that implement them.

![Two users open the same record and read timestamp T1; user A saves and the record is at T2; user B saves still holding T1 - without a check B overwrites A, with the optimistic check the save is refused](/cookbook/expert_more/lock-timeline.svg)

## Which Strategy?

Pick from the table, then read that strategy below.

| # | Strategy | "Locked by X" while editing | Protects against writes of other programs | Stateless | Best fit |
|---|---|---|---|---|---|
| 1 | No Locking | no | no | yes | Demos, sandboxes |
| 2 | Lock at Save | no | no (only refuses a save at the same moment) | yes | Single-app writers, low contention |
| 3 | Optimistic Check | no | yes, by timestamp | yes | Many concurrent users |
| 4 | Combined | no | yes, by timestamp | yes | **Production default** |
| 5 | Stateful Session | yes (enqueue) | lock-aware programs only | no (open session per user) | GUI-like feel, few users |
| 6 | Soft Lock | yes (Z table) | only through the save guard under it | yes | "Locked by Alice" UX |
| 7 | RAP Drafts | yes (RAP-managed) | lock-aware programs only | yes | A released draft-enabled BO exists |
| 8 | Lock-Manager Add-on | yes | lock-aware programs only | yes | Skip the boilerplate |

An SAP lock keeps out only programs that request the same lock, as `VA02` does. A program that writes the table without it is noticed by the timestamp check alone, so keep that check at save time next to (5) and (8).

Start with **(4) Combined** unless one of these tips the balance:
- The app is read-only → no lock needed
- A released, draft-enabled SAP BO already covers your object → **(7) RAP Drafts**
- You need a "locked by X since…" message at open → add **(6) Soft Lock** on top of (4), or use **(5) Stateful Session** for few users with a GUI-like feel
- A lock-manager add-on exists for your platform → **(8) Lock-Manager Add-on**

For the underlying concepts and trade-offs of statefulness, see [Statefulness](/cookbook/expert_more/statefulness).

## 1. No Locking
The user edits and saves, with no lock and no conflict check. Last save wins, silently. Fine for sandboxes and demos, not for production.

→ Full source: [`ZCL_SAMPLE_LOCK_1`](/cookbook/expert_more/lock_sources#lock-1)

## 2. Lock at Save
Hold no lock while the user edits. On save: acquire it, write, commit, and release — all in one roundtrip:
```abap
METHOD on_event_save.

  CALL FUNCTION `ENQUEUE_EVVBAKE`
    EXPORTING
      mode_vbak      = `E`
      mandt          = sy-mandt
      vbeln          = vbeln
    EXCEPTIONS
      foreign_lock   = 1
      system_failure = 2
      OTHERS         = 3.

  IF sy-subrc <> 0.
    client->message_box_display( `Locked by another user.` ).
    RETURN.
  ENDIF.

  UPDATE vbak SET auart = @auart WHERE vbeln = @vbeln.
  COMMIT WORK.

  CALL FUNCTION `DEQUEUE_EVVBAKE`
    EXPORTING
      mode_vbak = `E`
      mandt     = sy-mandt
      vbeln     = vbeln.

ENDMETHOD.
```

The `UPDATE vbak` stands for your own write. Write your own tables that way; change SAP standard tables such as `VBAK` only through the API SAP provides for them.

The lock exists for milliseconds, so this scales. But it protects only the write, not the edit: if a second user read the same record, saved first and released the lock, the first user's save overwrites that change. Pattern 3 catches this lost update.

→ Full source: [`ZCL_SAMPLE_LOCK_2`](/cookbook/expert_more/lock_sources#lock-2)

## 3. Optimistic Check
On read, remember the record's change timestamp in two attributes of the class, `token_aedat` and `token_tmstmp`. On save, re-read it and reject the save if it changed — the same idea as an HTTP ETag:
```abap
METHOD data_read.
  SELECT SINGLE aedat, UPD_TMSTMP FROM vbak
    WHERE vbeln = @vbeln
    INTO ( @token_aedat, @token_tmstmp ).
ENDMETHOD.

METHOD on_event_save.

  SELECT SINGLE aedat, UPD_TMSTMP FROM vbak
    WHERE vbeln = @vbeln
    INTO ( @DATA(now_aedat), @DATA(now_tmstmp) ).

  IF now_aedat <> token_aedat OR now_tmstmp <> token_tmstmp.
    client->message_box_display( `Record changed — please reload.` ).
    RETURN.
  ENDIF.

  " ...write and COMMIT WORK...
  data_read( ).   " the new timestamp, or the next save is rejected

ENDMETHOD.
```

No lock is held while the user edits, so this scales to many concurrent users. It also catches conflicts from outside your app (SE16, batch jobs, RFC).

Pick a column that *always* updates on writes. If anyone writes the table bypassing `AEDAT` / `UPD_TMSTMP`, the check silently misses conflicts. Two saves at the same moment can also both pass the check before either writes; pattern 4 closes that gap.

→ Full source: [`ZCL_SAMPLE_LOCK_3`](/cookbook/expert_more/lock_sources#lock-3)

## 4. Combined (recommended default)
**Lock at Save** plus the **Optimistic Check** is the safest stateless pattern and the production default. The enqueue refuses a second save while one is running, and the timestamp check catches every change made since the read. The save handler does both, in this order:
```abap
METHOD on_event_save.

  " 1. lock, so that no second save runs at the same time
  CALL FUNCTION 'ENQUEUE_EVVBAKE'
    EXPORTING
      vbeln        = vbeln
    EXCEPTIONS
      foreign_lock = 1
      OTHERS       = 2.
  IF sy-subrc <> 0.
    client->message_box_display( `Another user is saving this order. Try again.` ).
    RETURN.
  ENDIF.

  " 2. compare the timestamp with the one remembered on read
  SELECT SINGLE aedat, UPD_TMSTMP FROM vbak
    WHERE vbeln = @vbeln
    INTO ( @DATA(now_aedat), @DATA(now_tmstmp) ).

  IF now_aedat <> token_aedat OR now_tmstmp <> token_tmstmp.
    CALL FUNCTION 'DEQUEUE_EVVBAKE' EXPORTING vbeln = vbeln.
    client->message_box_display( `Record changed — please reload.` ).
    RETURN.
  ENDIF.

  " 3. write, commit, read the new timestamp, then release the lock
  " ...write and COMMIT WORK...
  data_read( ).   " the new timestamp, or the next save is rejected
  CALL FUNCTION 'DEQUEUE_EVVBAKE' EXPORTING vbeln = vbeln.

ENDMETHOD.
```

→ Full source: [`ZCL_SAMPLE_LOCK_4`](/cookbook/expert_more/lock_sources#lock-4)

## 5. Stateful Session
For SAP GUI-like behavior, call the lock function module when the app opens and switch the session to stateful. The lock survives the following roundtrips as long as the session stays alive:
```abap
IF client->check_on_navigated( ).

  CALL FUNCTION `ENQUEUE_EVVBAKE`
    EXPORTING
      mode_vbak      = `E`
      mandt          = sy-mandt
      vbeln          = vbeln
    EXCEPTIONS
      foreign_lock   = 1
      system_failure = 2
      OTHERS         = 3.

  IF sy-subrc = 0.
    client->set_session_stateful( ).
    " ...read the record and display the view, now that the lock is held...
  ELSE.
    client->message_box_display( `Locked by another user.` ).
    client->nav_app_leave( keep_messages = abap_true ).
    RETURN.
  ENDIF.

ENDIF.
```

While the app is open, `SM12` shows a lock entry for order `0000004711`. On exit, release it explicitly:
```abap
CALL FUNCTION `DEQUEUE_EVVBAKE`
  EXPORTING
    mode_vbak = `E`
    mandt     = sy-mandt
    vbeln     = vbeln.
client->set_session_stateful( abap_false ).
```

The snippet expects an app that was opened with `nav_app_call( )`. In an app started directly, `nav_app_leave( )` has nothing to return to and the app keeps the screen: after the lock is refused or released, display a read-only view there.

ABAP Cloud has no stateful session, so this pattern needs Standard ABAP. Each active user keeps an ABAP session open, and a leaked enqueue blocks the record until the session times out. A navigation to another app writes the app draft with a `COMMIT WORK`, which ends an open logical unit of work. See [Statefulness → Trade-offs](/cookbook/expert_more/statefulness#trade-offs).

→ Full source: [`ZCL_SAMPLE_LOCK_5`](/cookbook/expert_more/lock_sources#lock-5)

## 6. Soft Lock
A soft lock is a row in a custom Z table marking *"user X is editing object Y"*. It is **not** enforced by the SAP kernel — only your app code respects it. Use it for UX feedback ("locked by Alice since 09:32") and always on top of a save-time guard. A minimal schema (table `Z2UI5_SAMPLE_01` in the full source):

| Field      | Type        | Description           |
|------------|-------------|-----------------------|
| MANDT      | MANDT       | Client (key)          |
| VBELN      | VBELN_VA    | Object (key)          |
| USERNAME   | SYUNAME     | Editing user          |
| LOCKED_AT  | TIMESTAMPL  | When the lock started |

A user closing the browser without pressing *Release* leaves the row behind, so add a cleanup job that deletes entries older than, say, 30 minutes.

→ Full source: [`ZCL_SAMPLE_LOCK_6`](/cookbook/expert_more/lock_sources#lock-6)

## 7. RAP Drafts
RAP draft-enabled business objects manage locking themselves: the draft holds an exclusive lock for its owner while the user keeps editing — no stateful session, no `ENQUEUE_*` call. If a released SAP BO covers your object, this is usually the simplest path. See [Draft Handling](/cookbook/eml_cds_sql/draft_handling).

## 8. Lock-Manager Add-on
The community add-on [**lock-manager**](https://github.com/abap2UI5-addons/lock-manager) holds a real SAP lock across the roundtrips of a stateless app: a background job takes the enqueue on behalf of the web users, and a registry table records who holds what. A collision answers with *Locked by X* and names the web user, a lock can be released automatically after a set time, and shared and optimistic locks are supported next to the exclusive one. Install it like any other [add-on](/resources/addons), then set up its background job once, as its README describes. It needs Standard ABAP and occupies one background work process while a lock is held.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Stateful Sessions — Locks — ENQUEUE_E_TABLE and ENQUEUE_READ, end and restart the session | [`Z2UI5_CL_SMPS_APP_485`](https://github.com/abap2UI5/samples-stack/blob/main/src/06/z2ui5_cl_smps_app_485.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `06-stateful-locks` |
| Stateful Sessions — Navigation and Locks — every Next Lock View takes the next VARKEY, going back releases it | [`Z2UI5_CL_SMPS_APP_490`](https://github.com/abap2UI5/samples-stack/blob/main/src/06/z2ui5_cl_smps_app_490.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `06-stateful-locks` |

<!-- samples:end -->
