---
outline: [2, 4]
description: Take the finished walkthrough app to a real system — real data, a pinned release, the transport order, authorization, and the URL users start it from.
---
# Step 11: From Playground to Production

This step takes the app of [Step 10](/tutorials/step-10) from demo data to the
system your users work on. The class changes only where it touches data; the
rest is configuration, in the order the invoice app needs it.

The framework has to be installed on your development system: see the
[Quickstart](/get_started/quickstart).

## Make the Data Real

`data_read` and `data_update` are the **only** two methods that read or write
the table. Each carries the real statement as a comment, here for a table
`zinvoice` — put in your own table and fields:

- **`data_read`** — replace the `VALUE #( … )` demo table and the three
  `DELETE`s with the `SELECT`. `LIKE` is case-sensitive, the `NS` of the demo
  is not.
- **`data_update`** — add the `UPDATE` and its `COMMIT WORK`, and keep the line
  that changes `t_invoices`: it is what the table on the screen shows. Without
  the `COMMIT WORK` nothing is saved: the framework runs a `ROLLBACK WORK`
  after `main`.

Check three things against your table:

- **Dates.** If the column has the type `DATS`, type `delivery_date`,
  `date_from` and `date_to` as `d` and write the upper bound of the `SELECT` as
  `COND d( … THEN '99991231' … )`. The view stays as it is: a `d` travels in
  the same `yyyy-MM-dd` shape
  ([Formatter → Date](/cookbook/model/formatter#date)).
- **The key.** `product` identifies a row only in the demo data. Add the key
  fields of your table to `ty_s_invoice`, send them with the `EDIT` event
  (`t_arg` for more than one) and use them wherever the class finds a row by
  `product`: in `on_event`, in `data_update` and in the `UPDATE`.
- **The number of rows.** UI5 shows only the first 100 rows of a bound table.
  Set `growing` on the `Table` or raise the
  [size limit](/cookbook/model/size_limit) to show more.

Use only tables that exist on every system the app will reach: where one is
missing, the class has a syntax error.

## Pin the Framework

Install a [release](https://github.com/abap2UI5/abap2UI5/releases/) and not
`main`, and update when you decide to. The framework then does not change while
your app class travels through the landscape.

- What to do before go-live: [Go-Live Checklist](/configuration/productive_usage)
- What an update changes: [Release Notes](/resources/changelog) and
  [Deprecations](/resources/deprecations)
- New development decoupled from apps already in production:
  [renaming](/advanced/renaming) gives you a second, independently versioned
  installation of the framework

## Transport, in Order

abap2UI5 consists of ABAP objects and travels through the transport process you
already have, in this order. The
[Transport, Landscape](/configuration/transport) page has the details:

1. Transport the framework and the HTTP service first.
2. On the target system, activate the service: an imported ICF node is inactive
   until somebody activates it there. Adjust the
   [UI5 bootstrap source](/configuration/setup/ui5_bootstrapping) if production
   should load UI5 from somewhere else, for example without internet access.
3. Confirm the installation before your app arrives: start
   `z2ui5_cl_ui5_app_hi_world`, the test app that comes with the framework, as
   in the Quickstart's [first launch](/get_started/quickstart#_3-first-launch).
4. Then transport the invoice app.

If number 3 fails, the cause is the installation, not your app.

## Decide Who May Do What

**Authentication** — who gets in at all — is the logon procedure of the ICF node
`/sap/bc/z2ui5`, as for any other service. The framework's own defaults (a
Content-Security-Policy, security response headers, a CSRF check on every POST)
are already on: see [Security](/configuration/security). Some defaults suit the
first start, not production: work through the
[Go-Live Checklist](/configuration/productive_usage) once per system.

**Authorization** — who may do *what* — is yours to add. The framework runs no
check: whoever reaches the service can start the invoice app, read and save.
There are three places for a check, shown on the
[Authorization](/configuration/authorization) page:

| Place | Protects |
| --- | --- |
| The authorization field of the ICF node, object `S_ICF` | the whole service, without code |
| An HTTP handler of your own, on a node of your own | the whole service, with a check you write |
| `AUTHORITY-CHECK` at the top of `main` | this app |

The first two do not protect a single app: whoever reaches the service can start
any app, and one app can navigate to another. So check in the app class as well,
and once more in `data_update` if reading and writing need separate
authorizations.

## Give Users a Way In

Users start the app with this URL, or with the name of your own node in place of
`z2ui5`:

```
https://<host>:<port>/sap/bc/z2ui5?app_start=zcl_app_walkthrough
```

That URL can be a bookmark, an intranet link, or a tile:

- **S/4 Private Cloud and On-Premise**: a tile in the
  [Fiori Launchpad](/configuration/launchpad) is optional.
- **S/4 Public Cloud and BTP ABAP Environment**: business users cannot call the
  URL directly, they need the launchpad app and a tile. See
  [S/4 Public Cloud](/configuration/s4_public_cloud).
- **On a phone**: a tile in [SAP Mobile Start](/configuration/mobile_start).

[Deployment Scenarios](/configuration/installation) compares the systems.

## What to Take Away

- The database statements go into two methods, and a write needs its own
  `COMMIT WORK`
- Pin a release, and read the changelog when you move it
- Transport the framework, the service, then the app, with Hello World as the
  test in between
- Authentication is configuration on the ICF node; authorization is a check you
  add

Next, [Step 12](/tutorials/step-12) adds unit tests to the app class.
