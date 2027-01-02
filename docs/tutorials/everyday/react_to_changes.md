---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_011
  - z2ui5_cl_smps_app_012
description: Do something whenever a RAP business object changes - a log, a mail, a follow-up document. With business events raised in the save sequence and consumed by a handler class, and how the result reaches an abap2UI5 screen.
---
# React to Changes

Log, notify or create a follow-up document whenever a business object changes,
whichever program changed it. Code in the app's Save handler misses the changes
of other apps, Fiori elements UIs and background jobs. With RAP business events,
the business object announces the change and a handler class reacts.

You need ABAP Platform 2023 or later, or ABAP Cloud: a behavior definition can
declare events from 2022 on, the local handler of Step 3 came with 2023. The
worked example is package `05` of
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack):
`Z2UI5_CL_SMPS_APP_011` creates and changes tickets, `Z2UI5_CL_SMPS_APP_012`
shows the log the handler writes. To install it, see
[Getting the Sample](/tutorials/everyday/#getting-the-sample).

## The Shape of the Solution

| Part | Where it lives | What it does |
|---|---|---|
| **The event** | The behavior definition | Declares what the business object announces |
| **Raising** | The additional save of the behavior pool | Raises the event for what this transaction created or changed |
| **Consuming** | A handler class of its own | Reacts - here, writes a log row |
| **The screens** | Two abap2UI5 apps | One changes data, one shows what the handler did |

## Step 1: Declare What Is Announced

There are two kinds of event:

```abap
// notification event: the key, nothing else
event TicketCreated;

// data event: the state at the time of the change, typed by an abstract entity
event StatusChanged parameter Z2UI5_R_SMPS_TCK_STAT;
```

- A **notification** event carries the key. Take it when the handler needs the
  latest state, and read that state in the handler.
- A **data** event carries the state at the moment of the change, which may be
  outdated when the handler runs. Take it for an audit log, for example.

## Step 2: Raise in the Save Sequence

Raise the event in the additional save of the behavior pool, which sees what was
created and updated. Declare the additional save in the behavior definition with
`managed with additional save implementation in class …`, and redefine
`save_modified` in a local class that inherits from `cl_abap_behavior_saver`:

```abap
METHOD save_modified.
  IF create-ticket IS NOT INITIAL.
    RAISE ENTITY EVENT z2ui5_r_smps_tck~TicketCreated
      FROM VALUE #( FOR c IN create-ticket ( %key = VALUE #( TicketUUID = c-TicketUUID ) ) ).
  ENDIF.
  ...
ENDMETHOD.
```

A validation that refuses the save also prevents the event. The sample raises
`StatusChanged` for every updated ticket, also when the status stayed the
same.

## Step 3: Consume in a Handler Class

The handler is a local class that inherits from
`cl_abap_behavior_event_handler` and names the events it wants. It stands in
the local types of a global class declared `FOR EVENTS OF` the business
object, in the sample `Z2UI5_CL_SMPS_EVT_TCK`:

```abap
CLASS lhe_ticket DEFINITION INHERITING FROM cl_abap_behavior_event_handler.
  PRIVATE SECTION.
    METHODS on_ticket_created FOR ENTITY EVENT
      ticketcreated FOR ticket~TicketCreated.
ENDCLASS.
```

The declaration is the registration; nothing is registered anywhere else. An
event can have several handlers. Each receives all instances of the transaction
as one table, so the sample writes its log rows with one `INSERT`.

The handler runs **after** the transaction that raised the event, in a
session of its own. Two consequences:

- An error in the handler does not undo the change, and the user does not see
  it. Log or retry failures in the handler.
- The app that saved does not see the result in the same roundtrip. The log
  row exists a moment later.

## Step 4: Show the Result on Screen

The apps contain no event code: one changes tickets through EML, the other reads
the log table. The log screen shows a new row on its next read; the sample has a
refresh button for it.

For a screen that should update by itself:

- **Polling.** A timer that reads again every few seconds - fine for a
  monitor page. See [Timer](/cookbook/browser_interaction/timer).
- **Push.** The handler publishes a message through ABAP Messaging Channels,
  and the open screens receive it over a WebSocket - see
  [WebSocket](/cookbook/expert_more/websocket). On-premise only.

## What Fits Here, and What Does Not

| Reaction | Business event? |
|---|---|
| A log or audit trail of changes | Yes - a data event and an `INSERT` |
| A mail or a notification to someone | Yes - the handler sends it, see [Send by Mail](/tutorials/everyday/send_by_mail) |
| A follow-up document in another business object | Yes - the handler calls that business object with EML |
| A check that may refuse the save | No - that is a validation of the business object |
| A value that must be correct right after the save | No - that is a determination |

## Related

- [RAP](/cookbook/eml_cds_sql/rap) and [EML](/cookbook/eml_cds_sql/eml) -
  the business object and how the apps call it.
- [Timer](/cookbook/browser_interaction/timer) and
  [WebSocket](/cookbook/expert_more/websocket) - getting the result onto the
  screen without a click.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Ticket App — every create and update raises an entity event | [`Z2UI5_CL_SMPS_APP_011`](https://github.com/abap2UI5/samples-stack/blob/main/src/05/z2ui5_cl_smps_app_011.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `05-business-events` |
| Event Log App — what the handler wrote, newest first | [`Z2UI5_CL_SMPS_APP_012`](https://github.com/abap2UI5/samples-stack/blob/main/src/05/z2ui5_cl_smps_app_012.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `05-business-events` |

<!-- samples:end -->
