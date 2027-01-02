---
outline: [2, 4]
description: What one abap2UI5 roundtrip costs the system - a dialog work process for its duration, one draft row - how the draft table grows, what a stateful session pins, and the model size thresholds to watch.
---
# Sizing

abap2UI5 adds no server of its own. A roundtrip costs one dialog work process
while it runs, and one row in the draft table. This page has the formula and a
worked example for both. The figures are placeholders; the
[roundtrip monitor](/configuration/monitoring) measures yours.

## One Roundtrip

Every click that reaches the backend is one `POST` to the node. It occupies one
dialog work process for as long as it runs
([Performance](/configuration/performance#one-roundtrip) has the phases).

Nothing is kept after the response: no session, no enqueue, no open connection.
The next click of the same user may land on any work process of any application
server, because the app state is in the database. No server affinity is needed,
except for a [stateful session](#stateful-sessions).

So the number of busy dialog work processes is the click rate times the time a
click takes:

```
busy work processes ≈ clicks per second × seconds per click
```

200 users with 30 clicks an hour each make 1.7 clicks per second; at 0.3 seconds
per click that is 0.5 busy work processes on average. Size for the peak hour,
not for the average. The monitor reports the time per click as `ms_total`, the
[Admin Cockpit](/configuration/monitoring#admin-cockpit) as a p95 per app.

## What a Draft Row Holds

The draft is the app instance, serialized as XML: **every attribute of the
class, whatever its visibility, bound or not**. A private internal table of ten
thousand rows is in every draft row, read on every click and written back again.
A bound table is in the model sent to the browser as well. What follows for an
app is under
[Keep the Instance Small](/configuration/performance#keep-the-instance-small).

XML carries a tag per field, so a row is larger than the same data in the model.
To measure it, take the length of `DATA` in a row of `Z2UI5_T_01` the app wrote,
or read the size per app on the cockpit's *Drafts & Housekeeping* tab.

## Draft Table Growth

Every roundtrip of a stateless app inserts a row; only a timer tick that left
the app unchanged writes none. Two rules take rows away again:

- **Pruning, on every save.** The roundtrips of one app in one browser tab form
  a chain. A save keeps the newest `draft_keep_per_chain` drafts of its chain: 2
  by default, the newest and the one a retry of a lost response continues. The
  field of the
  [user exit](/advanced/extensibility/user_exits#set-config-http-post) takes 2
  to 50; 0 switches pruning off.
- **Expiry, on every app start.** Rows older than `draft_exp_time_in_hours` (4
  by default) are deleted, across all users. Only expiry removes the last drafts
  of a closed tab or a finished session -
  [Basis Runbook](/configuration/runbook#the-draft-table-z2ui5-t-01).

Pruning never deletes a draft something still points to:

- the drafts of the app stack: the app Back returns to, the app under a popup
- the draft of an app state link and the draft a route restore names
- every draft of an app whose
  [app state](/cookbook/event_navigation/navigation/app_state) hash is active,
  because its URL names each of them

So the table settles at the chains written to within one expiry window:

```
rows   ≈ app sessions within the expiry window × draft_keep_per_chain
         + the protected drafts
bytes  ≈ rows × average row size
```

An app session is one start of one app in one tab; every navigation to another
app starts a chain of its own and protects the draft it came from. An example;
replace every figure with your own:

| | Example value |
|---|---|
| users of abap2UI5 apps | 200 |
| app sessions per user within the expiry window | 5 |
| `draft_keep_per_chain` | 2 (the default) |
| average row size | 40 KB |
| rows in the table | 200 × 5 × 2 = 2,000, plus the protected drafts |
| size of the table | 2,000 × 40 KB ≈ 80 MB |

The number of roundtrips is not in that estimate: an app that polls every ten
seconds keeps two drafts, not one per tick. It counts in two cases:

- `draft_keep_per_chain = 0` in the exit, and every release before 1.151.0
- apps with an active app state hash

Then the table holds everything written within one expiry window, which is also
the upper bound for any installation:

```
rows   ≈ users × roundtrips per user per hour × expiry in hours
```

With 30 roundtrips per user per hour, the same 200 users write 200 × 30 × 4 =
24,000 rows in a four-hour window, 960 MB at 40 KB a row.

In operation, compare the row count with the estimate; the cockpit's *Drafts &
Housekeeping* tab shows the count and the sizes.

| You see | Cause |
|---|---|
| many more rows than estimated | no app has been started for a while, so no cleanup ran; or pruning is switched off; or an app keeps its app state hash active |
| a table too large for its row count | an app writes larger rows than assumed |

The app decides the row size; the exit decides the expiry and the number of
drafts kept.

A stateful app writes fewer rows than estimated: only where the URL carries the
draft (routing, app state) and on every navigation to another app.

## Stateful Sessions

`client->set_session_stateful( )` keeps the ABAP session of the app open from
that roundtrip on. Locks, open RFC connections and whatever the app does not
serialize survive between clicks. The price is **one open ABAP session per
active user of that app**, with its memory and its locks. The work process is
released after every roundtrip, but all roundtrips of the user go to the
application server that holds the session. Use it for a few internal,
low-traffic apps only.

The session ends in one of three ways:

- the app calls `set_session_stateful( abap_false )`
- the frontend's session-terminate ping arrives: a `HEAD` the frontend sends
  when the app ends (a restart or the component's exit)
- the ICF session times out; the framework sets no timeout, so check the
  system's value with Basis

Switch it off on every exit path. Stateful sessions do not exist on ABAP Cloud.
The trade-offs are on [Statefulness](/cookbook/expert_more/statefulness).

## Model Size

The browser receives the model of the bound attributes. Three things matter for
its size:

- **The binding size limit.** A list binding shows the first 100 rows until the
  app raises the limit with `cs_event-set_size_limit`, unless it is a table or
  list with `growing` - [More than 100 Rows](/cookbook/model/size_limit). A
  limit of ten thousand means ten thousand rows rendered, so pair a large limit
  with a control that pages or grows.
- **The cockpit's hints.** The Performance tab flags a model over 1 MB, a
  large response, a slow p95 and app state that grows from roundtrip to
  roundtrip.
- **Compression.** It cuts the transfer
  ([Basis Runbook](/configuration/runbook#icm-http)), not what the browser has
  to parse.

After go-live, size from what the monitor records per roundtrip:
`bytes_request`, `bytes_response`, `bytes_model`, the three phases and the time
the browser measured -
[Monitoring](/configuration/monitoring#what-a-roundtrip-reports).
