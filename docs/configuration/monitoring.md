---
outline: [2, 4]
description: Logging what abap2UI5 apps do in production - the roundtrip monitor z2ui5_if_ui5_monitor an installation implements, and the Admin Cockpit add-on that shows whether abap2UI5 is used, fast and safely configured.
---
# Monitoring

::: info New in 1.147.0
The monitor interface ships with abap2UI5 1.147.0 and later. The Admin Cockpit
add-on is installed from its own repository with abapGit, like every add-on.
:::

abap2UI5 logs no roundtrips by itself. To see usage, response times and errors
in production, install the Admin Cockpit or write a monitor class of your own:

| You are | You want | Read |
| --- | --- | --- |
| an administrator | to see whether abap2UI5 is used, fast and safely configured, without writing code | [Admin Cockpit](#admin-cockpit), the add-on |
| a developer | to write your own log of roundtrips | [The roundtrip monitor](#the-roundtrip-monitor), the interface the add-on is built on |

*Roundtrip* and *app draft* are explained in the
[Glossary](/get_started/glossary).

## Admin Cockpit

[**abap2UI5-addons/app-admin-cockpit**](https://github.com/abap2UI5-addons/app-admin-cockpit)
shows whether abap2UI5 is used, fast and safely configured. It is an abap2UI5
app: install it with abapGit next to the framework and start it with

```
?app_start=z2ui5_cl_cockpit_app
```

| Tab | What it shows | Needs the monitor |
| --- | --- | --- |
| Overview | active users and roundtrips today, p95 response time, error rate, draft table size, and the last 30 days | yes |
| Apps | per app class: users, sessions, roundtrips, average and p95 time, response and model size, errors, last use — plus the apps nobody has started in N days | yes |
| Errors | grouped by app, event, exception class and first line, with every occurrence and its full exception chain — and **Reproduce** for an occurrence | yes; Reproduce also needs the headless frontend |
| Performance | the slowest roundtrips with their phases, and hints: a model over 1 MB, large responses, a slow p95, growing app state | yes |
| Drafts & Housekeeping | rows, age, owners and expiry of the draft table; delete expired drafts, purge the cockpit's own log | no |
| Installation & Security | version, platform, user exit, UI5 bootstrap and theme, installed add-ons — and a **security traffic light**: CSRF origin check, hidden error details, a CSP without `'unsafe-eval'` and `'unsafe-inline'`, security headers, reachable developer add-ons, the cockpit's own access | no |
| Users | per user: days, roundtrips, errors, average time, apps and last use — by name only with user tracking set to plain names, otherwise under the pseudonym of the day | yes |
| Live | who is active now | partly |
| Agents | what AI agents did through the agent add-on's endpoint — shown when that add-on is installed | no; the agent add-on |
| Settings | monitor mode, slow threshold, retention, privacy mode, administrators, and the change log | no |

The tabs without the monitor work right after the installation. The checks
behind the traffic light (CSRF, CSP, response headers) are explained on
[Security](/configuration/security).

### Installation

1. Install the framework, 1.147.0 or later.
2. Install the cockpit with abapGit into a package of its own. It runs on ABAP
   Cloud and on Standard ABAP from 7.50; on 7.02 to 7.40 pull its branch `702`,
   together with the `702` branch of abap2UI5. Its UI needs UI5 1.71 or later.
3. Start the cockpit right away with `?app_start=z2ui5_cl_cockpit_app` and press
   *Claim the administrator role*, so that the administrator is you
   ([Who may open it](#who-may-open-it)).
4. Once every object of the package is active, set
   `cs_config-check_monitor_active = abap_true` in `set_config_http_post` of
   your user exit ([Switch it on](#switch-it-on)). Until then the usage, error
   and performance tabs stay empty. After the next click in any app, the
   Overview tab counts a roundtrip.

The HTTP handler stays as it is: the cockpit works on the shipped node
(`/sap/bc/z2ui5`) and on a node of your own.

Two settings of the cockpit need the exit: how many steps of a session are kept,
and who sees error details. To use them, replace the line of step 4 with this
call. It also switches the monitor on, unless the *Mode* setting is `OFF`:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_post.
  z2ui5_cl_cockpit_exit=>apply( CHANGING cs_config = cs_config ).
ENDMETHOD.
```

::: info The recorder needs the bodies
The cockpit also records the request and the response of each roundtrip, for its
session viewer and the screen playback. They come from the two body fields of
the [roundtrip structure](#what-a-roundtrip-reports), which exist from abap2UI5
1.153.0 on. On an older abap2UI5 the recorder stays empty.
:::

### Who may open it

The cockpit shows usage and configuration of the whole system and can delete
drafts. Everybody who reaches the ICF node can start it, so it checks access at
the top of its `main( )`, in this order:

1. **A class of your own implementing `z2ui5_if_cockpit_auth`** decides, when
   there is one. Of several, the first by name is used. A class that cannot be
   created denies.
2. **Otherwise the administrator list** on the Settings tab: everybody else sees
   "No authorization".
3. **As long as that list is empty**, the cockpit shows only the button *Claim
   the administrator role*. The first user who presses it becomes the
   administrator. Until then the security traffic light shows the cockpit's own
   access in red.

Add more administrators on the Settings tab; the last one cannot be removed
there. A class of your own looks like this:

```abap
CLASS zcl_my_cockpit_auth DEFINITION PUBLIC FINAL CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_cockpit_auth.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.


CLASS zcl_my_cockpit_auth IMPLEMENTATION.

  METHOD z2ui5_if_cockpit_auth~check.

    " basis administrators only
    AUTHORITY-CHECK OBJECT 'S_ADMI_FCD' ID 'S_ADMI_FCD' FIELD 'ST0R'.
    result = xsdbool( sy-subrc = 0 ).

  ENDMETHOD.

ENDCLASS.
```

`action` is `DISPLAY` (open the cockpit) or `CHANGE` (delete drafts, purge
logs, change settings and administrators, reproduce errors).

When the administrator has left, appoint a new one from a two-line report, a
console class (`if_oo_adt_classrun`) on ABAP Cloud or the class test environment
in SE24 or ADT:

```abap
" hand the cockpit to a named user ...
z2ui5_cl_cockpit_auth=>reset_admins( 'NEW_ADMIN' ).
" ... or empty the list, so the next user who opens the cockpit can claim it
z2ui5_cl_cockpit_auth=>reset_admins( ).
```

Both commit, and both are written to the change log.

### Privacy

No user names are stored by default. Users are counted under a pseudonym made
from the user name and a salt that is replaced every day. It cannot be traced
back to a name or linked to another day, so the cockpit shows "users per day"
and never "users per month". The Settings tab can switch the counting off, or to
plain user names.

Recording which employee used which application, when and how fast can be
subject to co-determination by a works council — in Germany under § 87 (1) no. 6
BetrVG, whether or not anybody intends to evaluate individuals. Agree plain user
names with your works council and your data protection officer before you switch
them on.

### Housekeeping as a job

One call deletes expired drafts, purges the cockpit's rows past their retention
and records the alerts for a high error rate or a slow p95:

```abap
z2ui5_cl_cockpit_job=>run( ).
```

On Standard ABAP put it into a report and schedule that in SM36; on ABAP Cloud
it is an application job. Every 15 minutes is a good interval for the alerts.
Without the job, the Overview tab shows what is exceeded right now but records
no alert.

### The change log

The Settings tab lists, newest first and with time and user:

- changes: administrators and roles, settings, deletions, purges, reproduced
  errors
- looks into other users' data: sessions opened or exported, searches in the
  drafts

The entries are in the table `Z2UI5_T_24` and are kept as long as the
aggregates.

### Reproducing an error

With the headless frontend from
[Step 12](/tutorials/step-12#testing-the-roundtrip) of the tutorial installed,
the detail of an error group offers **Reproduce…** for the selected occurrence.
It resumes the draft of the failed request and fires the same event again. The
cockpit then shows the exception chain, the messages of the app and the view the
roundtrip displayed.

::: warning It re-runs the app logic for real
Whatever the event writes, posts or sends happens again — as the administrator,
with the administrator's authorizations, and committed if the app commits. The
cockpit therefore offers it to administrators only (the `CHANGE` action), asks
before it starts and writes every replay to the change log first.
:::

What can be reproduced:

- **Stateless apps only** — a stateful app keeps no draft to resume.
- **Only drafts that still exist** — drafts expire, after 4 hours by default.
- **Only your own drafts** — abap2UI5 binds a draft to its owner. The cockpit
  knows the owner from the user name (user tracking with plain names) or from
  the pseudonym (the default, same UTC day only). Without either it still tries,
  and reports that there is no draft when it belongs to somebody else.
- **The event, not the values** — what the user typed in that roundtrip and
  the event's arguments are not recorded, so they are not replayed.

Without the headless frontend the cockpit does not offer the button.

### Agents

When the [agent add-on](/advanced/agents#in-production-the-agent-add-on) is
installed, the Agents tab reads its audit log and settings:

- whether the endpoint is enabled, the apps opted in, the app classes allowed
  or denied, and the agent administrators;
- calls per day, per app and per MCP client, each with two counts of calls that
  did not succeed. **Policy**: endpoint disabled, app not enabled for agents,
  event forbidden or reserved for a human. **Validation**: a wrong field or
  value, an unknown or expired session, an exception in the app;
- the last calls with operation, event, outcome and text — the user only with
  user tracking set to plain names.

The security traffic light gets a line for the endpoint: green when it is
disabled, red when it is enabled without an agent administrator, yellow when it
allows every app class or reaches no app at all.

### What the cockpit records

The cockpit writes aggregates per day, hour, app and event: counts, errors, the
time of each phase, sizes and a latency histogram for the p95. It also writes
one raw row for each failed or slow roundtrip. The Settings tab decides how much
and for how long:

| Setting | Default |
| --- | --- |
| Mode: `ALL`, `SAMPLE` (every error and a share of the rest, 10 percent by default), `ERRORS` or `OFF` | `ALL` |
| A roundtrip is slow from | 2000 ms |
| Retention of the raw rows and the users | 30 days |
| Retention of the aggregates | 400 days |
| Retention of the recorded bodies | 2 days; 0 stops recording them |
| Hint for a large response, a large model | 500 KB, 1024 KB |
| Alert for the error rate, for the p95 | 5 percent, 2000 ms; 0 switches a rule off |
| Roundtrips an alert needs at least | 20 |

The tables purge themselves once a day.

The request and the response body are stored unchanged, with every value the
user saw and typed. For a failed roundtrip the error text stands in for the
response body.

Roundtrips of a stateful app are written later, with the first roundtrip of the
same ABAP session that is not stateful
([why](#the-rules-an-implementation-lives-by)). A session that ends while still
stateful loses them.

## The roundtrip monitor

*For developers who write their own log. With the cockpit you need only
[Switch it on](#switch-it-on).*

`z2ui5_if_ui5_monitor` is part of the released API. Implement it in a class of
your own, in a package of your own: abap2UI5 takes the first class implementing
the interface, sorted by name. Its one method, `on_roundtrip`, is called once
per POST roundtrip, after the response is built, on success and on failure
alike.

It is not called for the page request (GET), for HEAD, or for a POST the
[CSRF check](/configuration/security#cross-site-request-forgery-csrf) rejected.

### Switch it on

The monitor is **off until the user exit switches it on**. Set
`check_monitor_active` in `set_config_http_post` of your
[user exit](/advanced/extensibility/user_exits):

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_post.
  cs_config-check_monitor_active = abap_true.
ENDMETHOD.
```

The field is read on every roundtrip, so setting it back to `abap_false`
stops the monitor on the next one — in a running stateful session too.

Switch the monitor on only after its package is pulled completely, active and
free of syntax errors. An exception of the method is caught. A syntax error in
the monitor class, or in any class it uses, is not: it is the short dump
`SYNTAX_ERROR`, on every roundtrip of every user.

### What a roundtrip reports

`on_roundtrip` receives one structure, `is_roundtrip`:

| Field | Content |
| --- | --- |
| `app` | the app class that answered, upper case — or the one that failed; empty when the request failed before an app was resolved |
| `event` | the event of this roundtrip, empty on a first start or a navigation |
| `draft_id`, `draft_id_prev` | the draft id the response carries and the one the request came with; `draft_id` is empty on failure, `draft_id_prev` on a first start |
| `uname` | the user |
| `check_sticky` | `abap_true` when the app runs in a stateful session — this decides the LUW, below |
| `check_start` | the first request of an app start |
| `timestampl` | when the roundtrip started, UTC |
| `ms_total`, `ms_load`, `ms_main`, `ms_render` | milliseconds in total and per phase: reading the request and the draft, the app's `main( )`, building the response and saving the draft |
| `bytes_request`, `bytes_response`, `bytes_model` | the sizes of the JSON strings in characters; the response and the model are 0 on failure, the model also when none was sent |
| `body_request`, `body_response` | the bodies themselves, as they went over the wire: the request the browser sent and the response JSON abap2UI5 answers with; `body_response` is empty on failure — from 1.153.0 on |
| `ms_client_prev` | how long the **previous** roundtrip took as the browser measured it, sent along with this request; 0 when unknown |
| `check_error`, `error_text`, `error_class` | whether it failed, the full exception chain as the error response renders it — with the same error id the user sees — and the class of the root cause |

A click on an expired draft (*Session expired - restart the app*) is reported as
a failure too. Its `error_text` contains
`NO_DRAFT_ENTRY_OF_PREVIOUS_REQUEST_FOUND`; leave it out when you count defects.

The two bodies hold every value the user saw and typed: a monitor that stores
them decides for how long and who may read them. Their format is no released
API: read it by name and tolerate what is missing.

### An implementation

This monitor keeps the slow and the failed roundtrips in `zmy_rt_log`, a table
you create with these fields and a key that is unique per roundtrip, such as the
client, `timestampl` and `uname`:

```abap
CLASS zcl_my_roundtrip_monitor DEFINITION PUBLIC FINAL CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_ui5_monitor.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.


CLASS zcl_my_roundtrip_monitor IMPLEMENTATION.

  METHOD z2ui5_if_ui5_monitor~on_roundtrip.

    " only what is worth reading later
    IF is_roundtrip-check_error = abap_false AND is_roundtrip-ms_total < 2000.
      RETURN.
    ENDIF.

    " a stateful app owns the LUW - committing here would commit its work
    IF is_roundtrip-check_sticky = abap_true.
      RETURN.
    ENDIF.

    TRY.
        " zmy_rt_log is a table of your own
        DATA(ls_log) = VALUE zmy_rt_log( app         = is_roundtrip-app
                                         event       = is_roundtrip-event
                                         uname       = is_roundtrip-uname
                                         timestampl  = is_roundtrip-timestampl
                                         ms_total    = is_roundtrip-ms_total
                                         error_class = is_roundtrip-error_class ).
        INSERT zmy_rt_log FROM @ls_log.
        COMMIT WORK.
      CATCH cx_root ##NO_HANDLER.
        " a monitor never breaks an app
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
```

### The rules an implementation lives by

- **It is synchronous.** The user waits for whatever the method costs. Keep it
  to a few single-row statements and decide early what to skip.
- **Its errors are ignored.** Anything the method raises is caught, and so is a
  class that cannot be instantiated: the log entry is lost, the app runs on. An
  error in the user exit, by contrast, stops the request.
- **Commit only when `check_sticky` is `abap_false`.** The LUW of a stateless
  app is empty when the monitor runs: committed on success, rolled back on
  failure. Issue `COMMIT WORK` yourself; it commits your own writes only. The
  LUW of a stateful app may hold uncommitted work and locks of the app. Keep the
  entry and write it on a later roundtrip that is stateless, or through a
  database connection of its own.
- **One monitor is called.** With two implementing classes on a system, the
  first by name wins. Next to the Admin Cockpit that is its
  `Z2UI5_CL_COCKPIT_MONITOR`: it sorts before every `ZCL_*` class, and yours is
  not called. A monitor that has to feed two consumers calls the second one
  itself.

A unit test, or a host without a class repository such as the framework on Node,
sets the monitor with `z2ui5_cl_ui5_srv_monitor=>set_monitor( )`, which bypasses
the switch.

## Next Steps

- [User Exits](/advanced/extensibility/user_exits) — the other interface the
  framework finds on its own, and the one whose errors stop the request
- [Security](/configuration/security) — what the cockpit's traffic light checks
- [Performance](/configuration/performance) — what to do about a slow p95
- [Agent-Operable Apps](/advanced/agents) — the same roundtrip, driven by an AI
  agent instead of a browser
- The [basis tools](https://github.com/abap2UI5-addons/app-basis-tools) — another add-on, for the system around the
  apps and not for abap2UI5 itself: background jobs and, on Standard ABAP,
  read-only lists of tRFC and qRFC, IDocs and short dumps
  ([Basis Runbook](/configuration/runbook#when-something-breaks))
