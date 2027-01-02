---
outline: [2, 4]
description: Which objects of an abap2UI5 installation travel from development to production, in which order, what is set per system, and what differs on ABAP Cloud and on a 7.02 system.
---
# Transport, Landscape

abap2UI5 is installed once, with abapGit, on the development system. From there
everything reaches quality and production through the landscape's transport
process - the framework is a package of workbench objects like any other. This
page says what travels, in which order, and what is set per system instead.

![The framework comes from GitHub to the development system with abapGit and goes on to quality and production by transport](/configuration/image-3.webp){ width=80% }

*abapGit is used once, on the development system. Every later system gets
the objects by transport.*

## What Travels

| Object | Type | Travels? |
|---|---|---|
| The framework package with its sub-packages (`src/00` to `src/03`) | classes, interfaces, one table, the ICF node and the BSP | yes - one transport, the whole package tree |
| `Z2UI5_T_01` | transparent table, delivery class A, client-dependent | the definition travels; its rows do not and must not - they are the drafts of the system they were written on |
| Your HTTP handler class, if you use a node of your own | class in your package | yes |
| A node of your own | `SICF` service | by your landscape's convention - [The ICF Node](#the-icf-node) |
| Your user exit class | class in your package | yes - its settings are code: the same exit runs on every system |
| BSP `Z2UI5` (launchpad only) | BSP application in the UI5 ABAP repository, part of the framework package (`src/03`) | yes, like any UI5 app deployed to the repository |
| abap2UI5-ext (only if your code uses the legacy objects) | package of its own: the predecessor view builder, the built-in popups, the utility classes | yes |
| The Admin Cockpit (optional) | package of its own, tables `Z2UI5_T_20` to `Z2UI5_T_28` and `Z2UI5_T_34` to `Z2UI5_T_38` | yes; its administrators and settings are table rows and are set per system |
| Your apps | one class per app, plus the texts, tables and other objects it uses | yes |

Pull the framework as a release tag: the one the
[Quickstart](/get_started/quickstart#_1-install-the-framework-via-abapgit) table
names for the system - on ABAP Cloud the tag `X.Y.Z-cloud`. Use the folder
logic `PREFIX` that its `.abapgit.xml`
declares. The sub-package names are derived from the root package you pick. A
package name is capped at 30 characters, so a long root name leaves the deeper
ones no room. [S/4 Public Cloud](/configuration/s4_public_cloud) shows the
dialog.

## The Order

1. **The framework.** The package tree, in one request. It has no
   dependency on anything of yours.
2. **The exit class**, and the handler class if you use a node of your own.
   They depend on the framework (`z2ui5_if_ui5_exit`,
   `z2ui5_cl_ui5_http_handler`), so they follow it - in the same request, or a
   later one.
3. **The ICF node.** Activate `/sap/bc/z2ui5`, or create or import your own
   and activate that: an imported node is not active until somebody activates
   it on that system. For the launchpad, activate the nodes of the BSP as well
   ([Fiori Launchpad](/configuration/launchpad#installation)).
4. **The tile configuration**, when the launchpad is used - the BSP `Z2UI5`
   is part of the framework package and travels with it
   ([Fiori Launchpad](/configuration/launchpad)).
5. **A Hello World check** on the target system before any app arrives:
   open the node, enter `z2ui5_cl_ui5_app_hi_world` on the start page,
   press **Check** and open the link. You should see the page *abap2UI5 -
   Hello World*. That verifies pull, handler, node, exit and table at once -
   the same check as the Quickstart's, on the production system.
6. **Your apps.** One class per app; whatever else the app uses - message
   classes, tables, CDS views, function modules - travels with it as it would
   for a report.

An upgrade is the same list again, minus the node:
[Versioning, Upgrade](/configuration/versioning).

## The ICF Node

The framework's node `/sap/bc/z2ui5` and its handler class
`z2ui5_cl_ui5_icf_handler` are objects of the framework package (`src/03`), so
they travel with it. Whether a node is active, its logon procedure, its
authorization field and its SSL requirements are set on the system it runs on:

- **Activation is per system**: after an import a node is inactive until it is
  activated there.
- A node of your own is a workbench object: abapGit serializes one, and `SICF`
  can put one into a transport request. Many landscapes create it by hand on
  every system instead. Check your landscape's convention.
- The authorization field of the node is checked against `S_ICF` and is the
  outer check of the installation - [Authorization](/configuration/authorization).
- The logon procedure and the SSO setup are standard ICF and belong to the
  Basis team's landscape conventions - [Basis Runbook](/configuration/runbook#the-icf-node).

## Per-System Settings

The user exit is one class, so its values are the same on every system unless
the exit decides otherwise. What may differ between development, quality and
production:

| Setting | Where | Why it may differ |
|---|---|---|
| `cs_config-src`, the UI5 bootstrap source | `set_config_http_get` | production loads UI5 from the system itself or a controlled host, a sandbox may use the CDN - [Bootstrapping](/configuration/setup/ui5_bootstrapping) |
| `cs_config-check_hide_error_details` | `set_config_http_post` | on in production; developers want the exception chain on the development system |
| the CSP and `t_security_header` | `set_config_http_get` | a host that only production loads from, a header a proxy already sets |
| `cs_config-check_trust_forwarded_host` | `set_config_http_post` | off on a system without a reverse proxy, on behind the web dispatcher - [Security](/configuration/security#cross-site-request-forgery-csrf) |
| `cs_config-check_monitor_active` | `set_config_http_post` | on where the cockpit's package is installed and active |

An exit that needs different values per system reads `sy-sysid` or a
customizing table of your own; the framework offers no per-system switch of
its own. Keep the branch small - an exit that is wrong on one system is a
production-only bug, and the cockpit's *Installation & Security* tab shows
what the exit produced on the system it runs on.

## Parallel Installations

Two installations of abap2UI5 cannot share a package name or an object name:
every object abapGit pulls is global in the system. To keep production apps on
one release while new development moves to another, install the framework a
second time under another prefix with the renaming build. Each copy has its own
package, draft table, node and exit, and the copies travel separately. See
[Namespaces, Renaming](/advanced/renaming).

## ABAP Cloud

On S/4 Public Cloud and BTP ABAP Environment the same objects exist, the
mechanics differ:

- abapGit for Eclipse (ADT) pulls the tag `X.Y.Z-cloud` into a package that
  belongs to a **software component**. The software component is what moves
  through the landscape, with abap2UI5 in it; see
  [S/4 Public Cloud](/configuration/s4_public_cloud).
- The HTTP service is a development object, so it travels with the component
  instead of being created per system. The pull brings the service `Z2UI5` with
  its handler and the IAM objects; you can create one of your own in ADT
  ([ABAP Cloud](/configuration/abap_cloud#the-handler)).
- On S/4 Public Cloud the endpoint itself needs `S_DEVELOP`, which rules it
  out for business users; the way to them is the frontend app and a tile -
  [Deployment Scenarios](/configuration/installation#s-4-public-cloud).
- Stateful sessions do not exist there; nothing of
  [Statefulness](/cookbook/expert_more/statefulness) applies.

## A 7.02 System

Below 7.50 the installation is the `702` branch - the same framework, its
syntax rewritten by abaplint - and the tag to pull is
`X.Y.Z-702` ([Downporting](/advanced/downporting)). What differs in the
transport:

- The branch brings the node `/sap/bc/z2ui5` and its handler, downported, but
  no BSP. Your exit class and your apps have to be in
  [7.02 syntax](/advanced/downporting#your-own-apps).
- Apps run from the node, or are reached from a newer system through the
  [RFC](/advanced/rfc) or [HTTP](/advanced/http) connector; a launchpad tile
  needs a release that has a launchpad.
- The draft table and the user exit are the same; so is the order above.
