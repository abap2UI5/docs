---
outline: [2, 4]
description: Take the finished walkthrough app to a real system — real data, a pinned release, the transport order, authorization, and the URL users start it from.
---
# Step 11: From Playground to Production

The app from [Step 10](/tutorials/step-10) has so far run in the playground,
or in your development system against demo data. This step takes it to the
system your users work on. It builds nothing new: everything it needs already
has a configuration chapter. What follows is those chapters in the order the
invoice app meets them.

If your framework installation is not done yet, that comes first — the
[Quickstart](/get_started/quickstart) is the end-to-end path, including the
verify step at its end.

## Make the Data Real

Step 10 gave every job its own method: `data_read` and `data_update` are the
**only** two methods that touch data. Each carries the real statement as a
comment, here for a table `zinvoice` — put in your own table and fields:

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

Only `SELECT` from tables that exist on every system the app will reach. A
dependency on an SD table, for example, compiles on your system and is a
syntax error on a system without SD.

## Pin the Framework

The framework should not change while your app class travels through the
landscape. There is no fixed "stable" version. Install a
[release](https://github.com/abap2UI5/abap2UI5/releases/) and not `main`, and
update when you decide to. Three pages help: the
[Go-Live Checklist](/configuration/productive_usage) explains the policy, the
[Release Notes](/resources/changelog) list every change, and the
[Deprecations](/resources/deprecations) page names what will be removed and what
replaces it. If other abap2UI5 apps already run in production and you want new
development decoupled from them, the Go-Live Checklist also points to the
[renaming feature](/advanced/renaming) — a second, independently versioned
installation of the framework.

## Transport, in Order

abap2UI5 ships as ABAP objects, so the way to production is the transport
process you already have — with one ordering rule, spelled out on the
[Transport, Landscape](/configuration/transport) page:

1. Transport the framework and the HTTP service first.
2. On the target system, activate the service if needed, and adjust the
   [UI5 bootstrap source](/configuration/setup/ui5_bootstrapping) if
   production should load UI5 from somewhere else — a system without internet
   access serves UI5 itself.
3. Confirm the installation before your app arrives: start
   `z2ui5_cl_ui5_app_hi_world`, the test app that comes with the framework, as
   in the Quickstart's [first launch](/get_started/quickstart#_3-first-launch).
4. Then transport the invoice app.

With that order a failure names its layer: a broken step 3 is installation,
not your app.

## Decide Who May Do What

Two questions, answered in two places — the
[Security](/configuration/security) page is the map:

**Authentication** — who gets in at all — is the ICF node's job, as for any
other service on your system: logon procedure, visibility, all of it on the
service node `/sap/bc/z2ui5` you activated in the Quickstart. The framework's
own defaults (a Content-Security-Policy, security response headers, CSRF
protection on every POST) are already on. Some defaults suit the first start,
not production: work through the
[Go-Live Checklist](/configuration/productive_usage) once per system.

**Authorization** — who may do *what* — stays yours, and the invoice app makes
it concrete: whoever reaches the service can press *Read Invoices*, and whoever
can open the edit dialog can press *Save*. The framework runs no check in
between. The [Authorization](/configuration/authorization) page shows the
three places to put one. Two decide who may reach the service at all: the
authorization field of the ICF node, checked against `S_ICF` without code, and
the HTTP handler - a handler of your own on a node of your own, because the
one the pull brings only hands the request to the framework. The third is the
app class: an `AUTHORITY-CHECK` at the top of `main` protects the operation
itself. Put one in `data_update` as well if reading and writing need separate
authorizations. If you check only at the service level, make sure users cannot
reach the app through navigation from another one.

## Give Users a Way In

Users start the app with the URL from the Quickstart:

```
https://<host>:<port>/sap/bc/<your_service>?app_start=zcl_app_walkthrough
```

That URL can be a bookmark, an intranet link, or a tile. The
[Deployment Scenarios](/configuration/installation) page says what launching
looks like per system, from the
[Fiori Launchpad](/configuration/launchpad) on S/4 Private Cloud and On-Premise
to the tile chain on [S/4 Public Cloud](/configuration/s4_public_cloud). On a
phone the app can be a tile in [SAP Mobile Start](/configuration/mobile_start).

## What to Take Away

- The split of Step 10 holds in production: the database statements go into two
  methods, and a write needs its own `COMMIT WORK`
- Pin a release, and read the changelog when you move it
- Transport bottom-up — framework, service, Hello World, then the app — so a
  failure names its layer
- Authentication is configuration on the ICF node; authorization is yours to
  set up, at the service level, in the app, or both
- Users start the app from a URL; everything else — tile, bookmark, home
  screen — is a wrapper around `?app_start=`

Next, [Step 12](/tutorials/step-12) protects the app against the next
change: unit tests against the app class, which the structure from Step 10
makes plain ABAP.
