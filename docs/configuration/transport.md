---
outline: [2, 4]
description: Which objects of an abap2UI5 installation travel from development to production, in which order, what is set per system, and what differs on ABAP Cloud and on a 7.02 system.
---
# Transport, Landscape

Install abap2UI5 once, with abapGit, on the development system. From there it
reaches quality and production by transport, like any other package. This page
says what travels, in which order, and what is set per system.

![The framework comes from GitHub to the development system with abapGit and goes on to quality and production by transport](/configuration/image-3.webp){ width=80% }

## What Travels

| Object | Type | Travels? |
|---|---|---|
| The framework package with its sub-packages (`src/00` to `src/03`) | classes, interfaces, one table, the ICF node and the BSP | yes - one transport, the whole package tree |
| `Z2UI5_T_01` | transparent table, delivery class A, client-dependent | the definition only - do not transport its rows, the drafts of one system |
| Your HTTP handler class, if you use a node of your own | class in your package | yes |
| A node of your own | `SICF` service | by your landscape's convention - [The ICF Node](#the-icf-node) |
| Your user exit class | class in your package | yes - the same exit runs on every system |
| BSP `Z2UI5` (launchpad only) | BSP application in the UI5 ABAP repository, part of the framework package (`src/03`) | yes, like any UI5 app deployed to the repository |
| abap2UI5-ext (only if your code uses the legacy objects) | package of its own: the predecessor view builder, the built-in popups, the utility classes | yes |
| The Admin Cockpit (optional) | package of its own, tables `Z2UI5_T_20` to `Z2UI5_T_28` and `Z2UI5_T_34` to `Z2UI5_T_38` | yes; its administrators and settings are table rows and are set per system |
| Your apps | one class per app, plus the texts, tables and other objects it uses | yes |

Pull the framework as a release tag: the one the
[Quickstart](/get_started/quickstart#_1-install-the-framework-via-abapgit) table
names for the system. Use the folder logic `PREFIX` and a short root package:
the sub-package names are derived from it, and a package name has at most 30
characters. [S/4 Public Cloud](/configuration/s4_public_cloud) shows the dialog.

## The Order

1. **The framework.** The package tree, in one request.
2. **The exit class**, and the handler class if you use a node of your own. They
   depend on the framework, so they go in the same request or a later one.
3. **The ICF node.** Activate `/sap/bc/z2ui5` or the node of your own. For the
   launchpad, activate the nodes of the BSP as well
   ([Fiori Launchpad](/configuration/launchpad#installation)).
4. **The tile configuration**, when the launchpad is used
   ([Fiori Launchpad](/configuration/launchpad)).
5. **A Hello World check** on the target system before any app arrives:
   open the node, enter `z2ui5_cl_ui5_app_hi_world` on the start page,
   press **Check** and open the link. The page *abap2UI5 - Hello World* shows
   that handler, node, exit and table work.
6. **Your apps**, with the message classes, tables, CDS views and function
   modules they use.

An upgrade is the same list again, minus the node:
[Versioning, Upgrade](/configuration/versioning).

## The ICF Node

The framework's node `/sap/bc/z2ui5` and its handler class
`z2ui5_cl_ui5_icf_handler` travel with the framework package (`src/03`). Set on
each system:

- **Activation**: after an import a node is inactive until it is activated
  there.
- **The authorization field** of the node, checked against `S_ICF`:
  [Authorization](/configuration/authorization).
- **The logon procedure**, SSO and SSL requirements:
  [Basis Runbook](/configuration/runbook#the-icf-node).

A node of your own travels when `SICF` puts it into a transport request or
abapGit serializes it. Many landscapes create it by hand on every system
instead: follow your landscape's convention.

## Per-System Settings

The same exit class runs on every system. Settings that may have to differ
between development, quality and production:

| Setting | Where | Why it may differ |
|---|---|---|
| `cs_config-src`, the UI5 bootstrap source | `set_config_http_get` | production loads UI5 from the system itself or a controlled host, a sandbox may use the CDN - [Bootstrapping](/configuration/setup/ui5_bootstrapping) |
| `cs_config-check_hide_error_details` | `set_config_http_post` | on in production; developers want the exception chain on the development system |
| the CSP and `t_security_header` | `set_config_http_get` | a host that only production loads from, a header a proxy already sets |
| `cs_config-check_trust_forwarded_host` | `set_config_http_post` | off on a system without a reverse proxy, on behind the web dispatcher - [Security](/configuration/security#cross-site-request-forgery-csrf) |
| `cs_config-check_monitor_active` | `set_config_http_post` | on where the cockpit's package is installed and active |

The framework has no per-system switch: an exit that needs different values
reads `sy-sysid` or a customizing table of your own. The Admin Cockpit, tab
*Installation & Security*, shows what the exit produced on the system it runs
on.

## Parallel Installations

To keep production apps on one release while new development moves to another,
install the framework a second time under another prefix, with the renaming
build: [Namespaces, Renaming](/advanced/renaming). Each copy has its own package,
draft table, node and exit, and the copies travel separately.

## ABAP Cloud

On S/4 Public Cloud and BTP ABAP Environment:

- abapGit for Eclipse (ADT) pulls the tag `X.Y.Z-cloud` into a package of a
  **software component**. The software component moves through the landscape,
  with abap2UI5 in it ([S/4 Public Cloud](/configuration/s4_public_cloud)).
- The HTTP service `Z2UI5`, its handler and the IAM objects travel with the
  component, and so does a service of your own
  ([ABAP Cloud](/configuration/abap_cloud#the-handler)).
- The endpoint needs `S_DEVELOP`, so business users need the deployed app and a
  tile ([Deployment Scenarios](/configuration/installation#s-4-public-cloud)).
- There are no stateful sessions: nothing of
  [Statefulness](/cookbook/expert_more/statefulness) applies.

## A 7.02 System

Below 7.50, pull the tag `X.Y.Z-702` ([Downporting](/advanced/downporting)). The
order above stays the same. What differs:

- There is no BSP. Apps run from the node, or are reached from a newer system
  through the [RFC](/advanced/rfc) or [HTTP](/advanced/http) connector.
- Your exit class and your apps have to be in
  [7.02 syntax](/advanced/downporting#your-own-apps).
