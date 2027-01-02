---
outline: [2, 4]
description: abap2UI5 below ABAP 7.50 - the downported branch supports NetWeaver 7.02 and later, generated from main automatically; how it works and why the framework is downportable.
---
# Downporting

abap2UI5 runs on ABAP 7.50 and later. Earlier releases, down to R/3 NetWeaver 7.02, use the downported version: pull the tag `X.Y.Z-702` instead of `X.Y.Z`. Your own apps have to be [7.02 syntax](#your-own-apps) too.

## Branch
Older systems use the `702` branch, installed by its tag `X.Y.Z-702`. The [Quickstart](/get_started/quickstart#_1-install-the-framework-via-abapgit) table lists the tag for every system:
| Branch    | System                |
|-----------| ----------------------------|
| main     | S/4 Private Cloud, S/4 On-Premise, R/3 NetWeaver ≥7.50 |
| cloud    | S/4 Public Cloud, BTP ABAP Environment |
| 702  |  R/3 NetWeaver 7.02 to 7.4x   |

Some sample projects and other repositories also ship a `702` branch.

## Installation
Follow the [Quickstart](/get_started/quickstart) with two adjustments:
1. Pull the `X.Y.Z-702` tag with abapGit, not the `702` branch: the branch is force-pushed on every rebuild. abapGit itself is 7.02-compatible
2. Activate the ICF node `/sap/bc/z2ui5` in `SICF`. The branch ships it with its handler `z2ui5_cl_ui5_icf_handler`, downported like the rest. A node of your own also works, with the handler class of the [Quickstart](/get_started/quickstart#a-node-of-your-own)

Then open the node in the browser. The branch brings no BSP for the Fiori Launchpad: that app needs a newer UI5 than these releases ship.

To reach these apps from the cloud, use the [RFC Connector](/advanced/rfc). It calls abap2UI5 apps on legacy systems via BTP destination and RFC and integrates them into Steampunk, S/4 Public Cloud, Fiori Launchpads, or SAP Mobile Start. The [HTTP Connector](/advanced/http) does the same over HTTP.

## Your Own Apps
An app written in 7.50 syntax does not activate on an older release. Write it in 7.02 syntax, or downport it with [abaplint](https://abaplint.org). A project made from the [app-template](/advanced/working_off_stack) has the configuration for it, `.github/abaplint/abap_702.jsonc`:

```sh
node scripts/check-702.mjs                             # does the app downport? changes nothing
npx abaplint --fix .github/abaplint/abap_702.jsonc     # downport, on a copy of the repository only
```

The second command rewrites every file under `src/`. Run it on a copy and pull the result into the 7.02 system, never commit it over your source.

## How It Works
The `702` branch is **generated** from `main` by a GitHub Actions workflow whenever the ABAP sources or the downport tooling change. The pipeline runs [abaplint](https://abaplint.org)'s downport rule (`abaplint --fix` with a 7.02 target configuration), which rewrites modern syntax into 7.02-compatible equivalents, for example:

- inline declarations `DATA(x) = ...` → separate `DATA` statements
- constructor expressions (`VALUE #( )`, `NEW #( )`, `CONV #( )`) → classic statements
- `xsdbool( )` → `boolc( )`
- a method call as a condition, `IF client->check_on_init( ).` → `IF client->check_on_init( ) IS NOT INITIAL.`
- string templates → concatenation where needed

Compatibility fix-ups follow (e.g. replacing exception types that don't exist on old releases), and the result is committed to the `702` branch. The downported version is therefore feature-identical with `main`, with no manual backport, and the main code line stays on 7.50 syntax.

Every pull request runs the same downport (`npm run downport`), so `main` stays downportable.

## Why abap2UI5 Is Downportable
Syntax rewriting is the last step. Four design principles keep the codebase compatible from ABAP 7.02 up to the newest ABAP Cloud:

**1. Only basic technology.** No OData services, CDS views, or new EML syntax: none of these exist on older ECCs. No SAP GUI or other statements forbidden in ABAP Cloud. Communication needs only a plain HTTP service (defined via SICF on-premise, via Eclipse in the cloud), the one technology available everywhere.

**2. Few SAP dependencies.** SAP APIs like `/UI2/CL_JSON` or function modules may be missing or behave differently on certain releases, and their availability per release is poorly documented. abap2UI5 replaces SAP dependencies with open-source projects where possible, above all [ajson](/technical/tools/ajson) for JSON handling: compatible from 7.02 to ABAP Cloud and bundled under the `z2ui5` namespace. [dotabap.org](https://dotabap.org) lists more open-source projects that can reduce your own dependencies.

**3. Version-independent code.** Where a dependency is unavoidable and SAP offers different APIs per language version (e.g. for generating UUIDs), a dynamic ABAP call uses the new API in ABAP for Cloud and falls back to the classic API in Standard ABAP. The result is one code line with no syntax errors on either side.

**4. Downportable syntax.** The main code line uses only 7.50 syntax that abaplint can rewrite for 7.02.

The same principles apply to any abapGit project that has to stay compatible with older releases.

## Background
How the downport came about: [Running abap2UI5 on older R/3 Releases](https://www.linkedin.com/pulse/running-abap2ui5-older-r3-releases-downport-compatibility-abaplint-mjkle).
