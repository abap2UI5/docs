---
outline: [2, 4]
description: The optional add-ons around abap2UI5 - HTTP and RFC connectors, a lock manager, table maintenance, launchpad KPIs - and the open-source projects it builds on.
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
it does, what it needs, how it is installed. This page only says which
add-ons this manual has a chapter about. The same catalog is published for
tools and AI assistants, as
[`llms.txt`](https://abap2ui5-addons.github.io/llms.txt) and
[`addons.json`](https://abap2ui5-addons.github.io/addons.json): for each add-on
when to use it, the classes an app calls and what it depends on.

| Add-on | Chapter |
| --- | --- |
| [custom-controls](https://abap2ui5-addons.github.io/custom-controls/){target="_self"} | [Custom Controls](/advanced/extensibility/custom_control) |
| [http-connector](https://abap2ui5-addons.github.io/http-connector/){target="_self"} | [HTTP Connector](/advanced/http) |
| [rfc-connector](https://abap2ui5-addons.github.io/rfc-connector/){target="_self"} | [RFC Connector](/advanced/rfc) |
| [launchpad-kpi](https://abap2ui5-addons.github.io/launchpad-kpi/){target="_self"} | [Fiori Launchpad](/configuration/launchpad) |
| [rap-ext](https://abap2ui5-addons.github.io/rap-ext/){target="_self"} | [RAP](/cookbook/eml_cds_sql/rap) |
| [admin-cockpit](https://abap2ui5-addons.github.io/admin-cockpit/){target="_self"} | [Monitoring](/configuration/monitoring) |
| [abap-agent-runtime](https://abap2ui5-addons.github.io/abap-agent-runtime/){target="_self"} | [Agent-Operable Apps](/advanced/agents) |
| [abap-cloud-gui](https://abap2ui5-addons.github.io/abap-cloud-gui/){target="_self"} | [Apps Written Like Reports](/advanced/report_style), [Migrating Classic Reports](/advanced/report_migration) |
| [lock-manager](https://abap2ui5-addons.github.io/lock-manager/){target="_self"} | [Lock](/cookbook/expert_more/lock) |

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
