---
outline: [2, 4]
description: The optional add-ons around abap2UI5 - popups and table layouts, HTTP and RFC connectors, a lock manager, a system cockpit, launchpad KPIs - and the open-source projects it builds on.
---
# Add-ons

abap2UI5 focuses on core capabilities — rendering views, handling events, and
exchanging data. What goes beyond that lives in add-ons: ready-to-use apps,
building blocks, integration, operations and the developer tools. Each is a
repository of its own in the
[abap2UI5-addons](https://github.com/abap2UI5-addons) organization, installed
with abapGit and versioned on its own.

**Build an app from the framework alone first.** A view, a dialog, a question,
a value help or a table is a few lines of your own with the client API, and
the app then needs nothing installed beside abap2UI5. An add-on is a second
installation every system of the app has to carry. Look at the catalog when
a requirement grows into a feature that would be a project of its own: table
layouts the user saves, select-options with variants, a lock held across
roundtrips, a classic report with a selection screen, a control UI5 does not
ship. At that point, check whether an add-on already does it before you write
it.

**Every add-on, with a page of its own, is on
[Addons & Tools](https://abap2ui5-addons.github.io/){target="_self"}** — what
it does, what it needs, how it is installed. This page says which add-ons
this manual has a chapter about, and names a few it has none for. The same
catalog is published for tools and AI assistants, as
[`llms.txt`](https://abap2ui5-addons.github.io/llms.txt) and
[`addons.json`](https://abap2ui5-addons.github.io/addons.json): for each add-on
when to use it, the classes an app calls and what it depends on.

| Add-on | Chapter |
| --- | --- |
| [custom-controls](https://abap2ui5-addons.github.io/custom-controls/){target="_self"} | [Custom Controls](/advanced/extensibility/custom_control) |
| [connector-http](https://abap2ui5-addons.github.io/connector-http/){target="_self"} | [HTTP Connector](/advanced/http) |
| [connector-rfc](https://abap2ui5-addons.github.io/connector-rfc/){target="_self"} | [RFC Connector](/advanced/rfc) |
| [connector-launchpad-kpi](https://abap2ui5-addons.github.io/connector-launchpad-kpi/){target="_self"} | [Fiori Launchpad](/configuration/launchpad) |
| [rap-ext](https://abap2ui5-addons.github.io/rap-ext/){target="_self"} | [RAP](/cookbook/eml_cds_sql/rap) |
| [app-admin-cockpit](https://abap2ui5-addons.github.io/app-admin-cockpit/){target="_self"} | [Monitoring](/configuration/monitoring) |
| [abap-agent-runtime](https://abap2ui5-addons.github.io/abap-agent-runtime/){target="_self"} | [Agent-Operable Apps](/advanced/agents) |
| [abap-cloud-gui](https://abap2ui5-addons.github.io/abap-cloud-gui/){target="_self"} | [Apps Written Like Reports](/advanced/report_style), [Migrating Classic Reports](/advanced/report_migration) |
| [lock-manager](https://abap2ui5-addons.github.io/lock-manager/){target="_self"} | [Lock](/cookbook/expert_more/lock) |
| [embed-excel](https://abap2ui5-addons.github.io/embed-excel/){target="_self"} | [Excel Add-in](/integration/excel) |
| [embed-teams](https://github.com/abap2UI5-addons/embed-teams) | [Microsoft Teams](/integration/teams) |
| [embed-mobile](https://abap2ui5-addons.github.io/embed-mobile/){target="_self"} | [Native Mobile Shell](/integration/mobile_shell) |

Four more have no chapter here and answer questions that come up often:

- [`ui-toolkit`](https://abap2ui5-addons.github.io/ui-toolkit/){target="_self"} —
  popups to confirm, choose, enter and upload, tables and forms with layouts
  the user saves, and select-options with selection variants. It replaced the
  three add-ons popups, layout-management and range-filter.
- [`app-system-cockpit`](https://abap2ui5-addons.github.io/app-system-cockpit/){target="_self"} —
  display and maintain database tables, export and import their content, and
  the application log, background jobs, lock entries and transports of copies
  in the browser. It replaced se16n, table-maintenance and
  table-content-loader.
- [`app-pdf-forms`](https://abap2ui5-addons.github.io/app-pdf-forms/){target="_self"} —
  an editor that draws a PDF form and exports it as an ABAP class. The engine
  that prints the class is
  [`abap-pdf`](https://github.com/abap-util/abap-pdf), plain ABAP that needs
  neither the editor nor abap2UI5.
- [`technical-api`](https://github.com/abap-util/technical-api) of the
  `abap-util` organization — the application log, mail, background jobs,
  locks, XLSX and more behind one class, for ABAP Cloud and Standard ABAP. It
  is plain ABAP too, and meant to be copied into a project under the
  project's own name.

An add-on that was replaced stays installable: its repository carries the
prefix `legacy-` and its page on Addons & Tools names the successor.

## Namespaces & Tables

Installed in one system, the core and every add-on share one set of names.
[Namespaces & tables](https://abap2ui5-addons.github.io/namespaces/){target="_self"}
lists every ABAP object of the core and of each add-on. For each it names the
name segment of its classes (`z2ui5_cl_<segment>_…`), its table numbers
(`z2ui5_t_NN`, with the ones still free), its ICF nodes and its BSP
applications. It also shows where two of them collide. Check it before you name
a class or number a table of a new add-on.

## Open Source Projects

Other open-source projects use abap2UI5 — try them out:

|  Repository | Description |
| ------------- | ------------- |
| [The Quest](https://github.com/nomssi/axage)  | A wizard's adventure game built on the AXAGE game engine |
| [Advent of Code](https://github.com/joltdx/abap-advent-2023-template) | Template for the Advent of Code 2023 in ABAP  |
| [Generic DDIC Searchhelp](https://github.com/axelmohnen/a2UI5-generic_search_hlp) | Generic DDIC searchhelp builder  |

## Contribution

Built a feature or your own open-source project with abap2UI5? Contribute to
existing repositories or start your own. Add your project here so others can
find, use, and contribute to your work.
