---
outline: [2, 4]
description: Which abap2UI5 tag or branch belongs to which system - S/4 Public Cloud, BTP ABAP Environment, S/4 Private Cloud, on-premise, NetWeaver from 7.02 - and whether business users can use the plain HTTP endpoint there.
---
# Deployment Scenarios
Look up your system here: which release tag to pull, whether business users can use the HTTP endpoint directly, and whether you need the launchpad app as well. abap2UI5 runs from NetWeaver 7.02 on, in Standard ABAP and ABAP for Cloud. The installation itself is in the [Quickstart](/get_started/quickstart).

## Which System, Which Setup

| System | What to pull | Can business users use the HTTP endpoint? | Launchpad app needed? | Guide |
|---|---|---|---|---|
| S/4 Public Cloud | tag `X.Y.Z-cloud`, with abapGit for Eclipse | no - the endpoint needs the `S_DEVELOP` authorization | yes, plus a tile | [S/4 Public Cloud](/configuration/s4_public_cloud) |
| BTP ABAP Environment | tag `X.Y.Z-cloud`, with abapGit for Eclipse | no - same as S/4 Public Cloud | yes, plus a tile | [ABAP Cloud](/configuration/abap_cloud) |
| S/4 Private Cloud | tag `X.Y.Z` | yes | only for the Fiori Launchpad | [Fiori Launchpad](/configuration/launchpad) |
| S/4 On-Premise | tag `X.Y.Z` | yes | only for the Fiori Launchpad | [Fiori Launchpad](/configuration/launchpad) |
| R/3 NetWeaver 7.50 and later | tag `X.Y.Z` | yes | only for the Fiori Launchpad, where the release has one | [Fiori Launchpad](/configuration/launchpad) |
| R/3 NetWeaver 7.02 to 7.4x | tag `X.Y.Z-702`, the downported build of the same release | yes | not available - the branch brings no launchpad app | [Downporting](/advanced/downporting) |

`X.Y.Z` is the number of the newest release; the [Quickstart](/get_started/quickstart#_1-install-the-framework-via-abapgit) says how to find it. Every release is these three tags with the same number; the `-cloud` tag exists from 1.153.0 on ([below](#frontend-branches)).

Each of these is also published in the registered namespace `/Z2UI5/`, on the branches `standard-#z2ui5#`, `702-#z2ui5#` and `cloud-#z2ui5#`: see [Namespace /Z2UI5/](/configuration/namespace).

## What a Pull Brings {#frontend-branches}

One pull brings everything, from 1.151.0 on also the ICF node `/sap/bc/z2ui5`, its handler `z2ui5_cl_ui5_icf_handler` and the BSP `Z2UI5` for the launchpad (package `src/03`). What is left is to activate the node in `SICF` ([Quickstart](/get_started/quickstart#_2-activate-the-http-service)) or, on ABAP Cloud, the pulled objects ([S/4 Public Cloud](/configuration/s4_public_cloud#_2-mass-activate-the-imported-artifacts)).

The repository has three branches to install from:

| | `main` | `702` | `cloud` |
|---|---|---|---|
| System | S/4 Private Cloud, S/4 On-Premise, R/3 NetWeaver 7.50 and later | R/3 NetWeaver 7.02 to 7.4x | S/4 Public Cloud, BTP ABAP Environment |
| What to pull | tag `X.Y.Z` | tag `X.Y.Z-702` | tag `X.Y.Z-cloud` (from 1.153.0 on) |
| What abapGit pulls | `src/`: the framework (`src/00` to `src/02`) and the service package `src/03` | `src/`, downported to 7.02 syntax | `src/`: the same framework, with the ABAP Cloud service package in place of `src/03` |
| The service in `src/03` | the ICF node `/sap/bc/z2ui5`, its handler on `if_http_extension`, the BSP `Z2UI5` | the ICF node and its handler - no BSP: the launchpad app needs a newer UI5 than these releases ship | the HTTP service `Z2UI5` (`/sap/bc/http/sap/z2ui5`), its handler on `if_http_service_extension`, the IAM app and the business catalog |
| The launchpad app | the BSP, pulled with the rest | none | the Fiori project in `app/`, which you deploy ([S/4 Public Cloud](/configuration/s4_public_cloud#_4-deploy-the-ui5-app-optional)) |
| How it is published | the source: every change lands here | generated from `main` whenever the ABAP sources or the downport tooling change | generated from `main` on every push |
| After an abap2UI5 upgrade | nothing else to pull | nothing else to pull | nothing to deploy again |

- **On ABAP Cloud, deploy `app/`, not `app_source/`.** Both are on the branch `cloud`, but only `app/` has the HTTP service as its backend URL. `app_source/` points at the ICF node.
- **The BSP and the deployed cloud app always run the backend's version.** They load the frontend from the node or the HTTP service at run time.
- **Do not pull a tag `X.Y.Z` without a suffix on ABAP Cloud.** Its `src/03` holds the ICF node, a handler on `if_http_extension` and the BSP, none of which exists there.

::: tip Coming from the frontend repository
Until 1.151.0 (2026-11-25) the BSP and the cloud HTTP service came from a second repository, abap2UI5/frontend (branches `standard`, `standard_v2`, `standard_new`, `cloud`, `cloud_v2`, `cloud_new`). It is retired; those branches stay available, frozen at 1.150.0. If an abapGit repository on your system still points at one of them:

1. Remove that repository from abapGit **without deleting its objects**.
2. Pull abap2UI5, the tag for your system. The node, the BSP, the HTTP service and the IAM objects keep their names, so a target mapping or a tile stays as it is.
3. Delete the old handler `Z2UI5_CL_LP_HANDLER`; nothing names it after the pull.

If the repository held the legacy objects instead - the view builder, popups and utility classes, which were there from 2026-11-17 to 2026-11-25 - change its URL to [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) and pull; see [Deprecations](/resources/deprecations#utility-classes).
:::

## S/4 Public Cloud
The HTTP endpoint needs `S_DEVELOP` authorization, so only developers can use it. For business users, deploy the app of the branch `cloud` and add a tile: [S/4 Public Cloud](/configuration/s4_public_cloud) has the steps, [ABAP Cloud](/configuration/abap_cloud) what else differs there.

## S/4 Private Cloud
Business users can use the HTTP endpoint; you manage its authorizations as for any ICF service. For the SAP Fiori Launchpad, use the BSP `Z2UI5` the pull brings: [Fiori Launchpad](/configuration/launchpad).

## S/4 On-Premise
The same as [S/4 Private Cloud](#s-4-private-cloud).

## R/3 NetWeaver
The same as [S/4 Private Cloud](#s-4-private-cloud). Whether you can add the apps to a Launchpad depends on your release.

## R/3 NetWeaver (<7.50)
Below 7.50, down to 7.02, pull the tag `X.Y.Z-702`: the same release in 7.02 syntax, without the BSP for the launchpad. See [Downporting](/advanced/downporting).

## BTP ABAP Environment
The same as [S/4 Public Cloud](#s-4-public-cloud): both are ABAP Cloud.
