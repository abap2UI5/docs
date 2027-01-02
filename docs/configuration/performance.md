---
outline: [2, 4]
description: What one abap2UI5 roundtrip costs, what an app does to keep it small, and how to measure it with the roundtrip monitor.
---
# Performance

The time a user waits is mostly the time of a
[roundtrip](/get_started/glossary), and the app decides most of what one costs.
This page says what to change in an app that is slow; [measure](#measuring-it)
first. What a roundtrip costs the system - work processes and table rows - is on
[Sizing](/configuration/sizing).

| I want to… | Section |
| --- | --- |
| know where the time goes | [One Roundtrip](#one-roundtrip) |
| stop rebuilding the view | [Call `view_display( )` Once](#call-view-display-once) |
| keep the draft small | [Keep the Instance Small](#keep-the-instance-small) |
| show a table of thousands of rows | [Large Tables](#large-tables) |
| react without the backend | [Events Without a Roundtrip](#events-without-a-roundtrip) |
| handle an event on every keystroke | [Keystroke Events](#keystroke-events) |
| run work that takes minutes | [Work That Outlasts a Roundtrip](#work-that-outlasts-a-roundtrip) |
| measure | [Measuring It](#measuring-it) |

## One Roundtrip

A roundtrip is one `POST` that occupies one dialog work process for three
phases. The [roundtrip monitor](/configuration/monitoring#what-a-roundtrip-reports)
reports each of them:

| Phase | What happens | What makes it expensive | Monitor field |
| --- | --- | --- | --- |
| load | the request is parsed, the draft row is read and the app instance deserialized from it | a large instance: every attribute is in the draft | `ms_load` |
| main | your `main( )` runs, including a hop to another app in the same roundtrip | your code - a `SELECT` per click, a loop over a large table | `ms_main` |
| render | the view and the model are serialized, the new draft row is written and committed | a large view sent again, a large bound model, a large instance | `ms_render` |

The framework keeps the transfer small in both directions:

- **Browser to backend.** The browser sends only the paths the user changed
  (a delta), so read-only and untouched fields cost nothing on the way back.
- **Backend to browser.** An event that changes nothing bound sends no model. An
  event that changes a bound value sends the model of the open views, popups and
  popovers.
- **Compression.** The page and the JSON are compressed where the browser
  accepts it ([Basis Runbook](/configuration/runbook#icm-http)).

The release notes name three measured effects:

| Release | Change | Measured |
| --- | --- | --- |
| 1.147.0 | a bound table of flat rows and a flat structure are written to JSON directly | a start roundtrip with 4000 bound rows: 1.1 s to 0.6 s |
| 1.147.0 | the developer tools are a second bundle, loaded the first time they open | the page the browser loads first is about a fifth smaller |
| 1.151.0 | the frontend is a cached, smaller bundle that loads while UI5 boots | the first view is on screen about 0.5 s earlier |

Each figure comes from one setup of the framework. Your system has others:
[measure them](#measuring-it).

## Call `view_display( )` Once

The largest saving an app controls is **not** rebuilding the view on every
event:

- **`client->view_display( )`** sends a new XML view and its model. UI5
  destroys the current view and creates a new one from scratch. Call it on
  initialization and navigation, and when the view's *structure* changes.
- **Change your bound attribute and return.** The framework sends what changed
  by itself. UI5 re-renders only the affected controls and keeps the scroll
  position, the focus and what the user typed elsewhere.

```abap
METHOD z2ui5_if_app~main.

  IF client->check_on_navigated( ).
    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

            )->ele( `Page`
                )->a( n = `title` v = `My App`

                )->tag( `Text`
                    )->a( n = `text` v = client->_bind( mv_text )
                )->tag( `Button`
                    )->a( n = `text`  v = `update`
                    )->a( n = `press` v = client->_event( `UPDATE` ) ).

    client->view_display( view->stringify( ) ).
  ELSEIF client->check_on_event( `UPDATE` ).
    " no view_display( ), and nothing else either - the changed value is
    " pushed with the response
    mv_text = `new value`.
  ENDIF.

ENDMETHOD.
```

There is no call that pushes the model. The model-update methods an older app
still calls were removed in 1.151.0; delete the calls
([Deprecations](/resources/deprecations)).

Show a value through a bound attribute instead of writing it into the view. A
button text built with `COND #( )` while the view is built is fixed until the
next `view_display( )`; bound to an attribute, it changes with the attribute.

## Keep the Instance Small

Every attribute of the class is in the draft, whatever its visibility, bound or
not, and is read and written on every click
([Sizing](/configuration/sizing#what-a-draft-row-holds)). The model sent to the
browser holds only what is bound. So:

- **Declare public attributes for what the view shows.** `_bind( )` needs a
  public attribute; data the view does not show has no reason to be one.
- **Keep large data out of the instance; making it private is not enough.**
  Select it in the event that needs it, hold a key instead of a result set,
  or bind the part the user sees and keep the rest in the database.
- **A bound table is paid twice:** in the draft row and in the model. The
  [Admin Cockpit](/configuration/monitoring#admin-cockpit) flags a model over 1
  MB.
- **Follow the usual ABAP rules** - no `SELECT` in a loop, a sorted or hashed
  table for reads by key.

## Large Tables

A table bound with `_bind( )` is serialized into the draft on every roundtrip,
and travels whole whenever the model is sent. For a few hundred rows that is
fine. For thousands, page in the app:

- **The size limit does not help.** A list binding shows 100 rows; only a table
  or list with `growing` and a `sap.ui.table.Table` are not cut there. Raising
  the limit with `cs_event-set_size_limit`
  ([More than 100 Rows](/cookbook/model/size_limit)) shows more rows, but every
  row is still sent, parsed and held by the browser.
- **Paging in the app does.** Bind only the rows on screen and read the next
  page on an event - a *More* button, or *Previous* and *Next*
  ([Paging in the App](/cookbook/model/tables#paging-in-the-app)). Neither the
  model nor the draft then holds more than the rows the user has seen.

For a list the user searches rather than scrolls, read only the rows that match,
one read per search.

## Events Without a Roundtrip

Three things run in the browser alone:

- **A frontend action in the view.** `client->follow_up_action( )` as the
  value of an event attribute runs when the user clicks, and `main( )` is not
  called - closing a popup, moving the focus, copying a text, filtering a
  table bound with `_bind( )` through `cs_event-binding_call`
  ([Frontend Actions](/cookbook/event_navigation/frontend)).
- **An expression binding.** `visible`, `enabled` or a text computed from
  other bound values in the browser - a field that shows when a checkbox is
  ticked needs no event at all
  ([Expression Binding](/cookbook/model/expression_binding)).
- **A formatter.** The browser formats the value for display
  ([Formatter](/cookbook/model/formatter)).

## Keystroke Events

`liveChange` and similar events fire on every keystroke. Each is a roundtrip,
and while one runs the busy guard drops the next. Two flags of `_event( )` fix
that
([Handling Events in ABAP](/cookbook/event_navigation/backend#the-per-wire-options-s-ctrl)):

```abap
)->tag( `SearchField`
    )->a( n = `value`      v = client->_bind( mv_search )
    )->a( n = `liveChange` v = client->_event(
                                 val    = `SEARCH`
                                 s_ctrl = VALUE #( check_queue_last = abap_true
                                                   check_no_busy    = abap_true ) ) )
```

- `check_queue_last` keeps the **last** event fired while a roundtrip is in
  flight and sends it once the response has landed. So the backend ends on the
  field's current value, and the roundtrips do not pile up.
- `check_no_busy` keeps the busy overlay down while the user types.

A search on `search` (Enter) instead of `liveChange` needs neither and costs one
roundtrip per search.

## Stateful Sessions

Stateful mode is no speed-up for ordinary apps.
`client->set_session_stateful( )` keeps one ABAP session open per active user,
for a resource that is expensive to rebuild on every request or has to stay
open, such as a lock or an RFC connection. The price is on
[Sizing](/configuration/sizing#stateful-sessions), when to use it on
[Statefulness](/cookbook/expert_more/statefulness).

## The Draft Table

Every roundtrip of a stateless app inserts a row of the size of the
[instance](#keep-the-instance-small) into `Z2UI5_T_01`, except a timer tick that
changed nothing. How the table grows and is pruned is on
[Sizing](/configuration/sizing#draft-table-growth); the expiry, the cleanup and
what to watch are on the
[Basis Runbook](/configuration/runbook#the-draft-table-z2ui5-t-01).

## Work That Outlasts a Roundtrip

The system limits how long a request may run
([Basis Runbook](/configuration/runbook#icm-http)). Work that takes minutes - a
large import, a month of forms - belongs in a background job: the handler
schedules it and returns, and the app shows the result when the job is done.

`z2ui5_cl_utk_pop_job` of the
[ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit) schedules a
job as the current user, at once or at a date and time, once or repeated. Give
the popup the job of your platform, or of both:

```abap
client->nav_app_call( z2ui5_cl_utk_pop_job=>factory(
    i_report   = `ZMY_REPORT`            " Standard ABAP: the report ...
    i_variant  = `DEFAULT`               " ... and its variant
    i_template = `ZMY_JOB_TEMPLATE`      " ABAP Cloud: the job template of an application job
    i_job_text = `Recalculate the stock` " ABAP Cloud: its description
    i_params   = VALUE #( ( name = `P_PLANT` t_range = VALUE #( ( low = `1000` ) ) ) ) ) ).
```

- **Standard ABAP.** The report with its variant, once or every hour, day,
  week or month.
- **ABAP Cloud.** An application job of the job template, with the values of
  `i_params`, once or every day or week. The job template has to exist;
  without `i_template` the popup says that nothing can be scheduled. ABAP
  Cloud has no API that lists jobs, so the popup remembers the jobs it
  scheduled, per user (`z2ui5_cl_utk_pop_job=>history_read( )`). A job
  scheduled another way is not in that list.

To look at the jobs afterwards, the
[basis tools add-on](https://github.com/abap2UI5-addons/app-basis-tools) has a
Background Jobs tool (`?app_start=z2ui5_cl_asc_app_job`): on Standard ABAP the
jobs of a name, user, status and time span with their job log, as in SM37; on
ABAP Cloud the application jobs scheduled through the popup, with their status.
Both add-ons are installed separately with abapGit.

## Measuring It

**In your own browser, without any setup:** press `Ctrl+F12` in the app (it does
not open where `check_hide_error_details` is on). The *Roundtrips* tab of the
[developer tools](/configuration/debugging#developer-tools) lists the total
time, the time of network and backend, the render time and the size of the
request and the response.

**For all users, with the phases:** the
[roundtrip monitor](/configuration/monitoring#the-roundtrip-monitor), from
abap2UI5 1.147.0 on. Install the
[Admin Cockpit](/configuration/monitoring#admin-cockpit), which shows p95 times
per app and hints such as a large model, or implement `z2ui5_if_ui5_monitor` in
a class of your own.

Read the phases against the [table at the top](#one-roundtrip):

| Large value | Look at |
| --- | --- |
| `ms_load` together with `ms_render` | the instance |
| `ms_main` | your code |
| `bytes_model` | the bound data |

## Still Slow?

Build a small sample that shows the problem and send it as a pull request to the
[samples repository](https://github.com/abap2UI5/samples). The maintainers check
whether the framework can be made faster.
