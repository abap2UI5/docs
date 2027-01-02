---
outline: [2, 4]
description: abap2UI5 below ABAP 7.50 - the downported branch supports NetWeaver 7.02 and later, generated from main automatically; how it works and why the framework is downportable.
---
# Downporting

abap2UI5 runs on ABAP 7.50 and later. Earlier releases, down to R/3 NetWeaver 7.02, use the downported version: pull the tag `X.Y.Z-702` instead of `X.Y.Z`. Your own apps have to be [7.02 syntax](#your-own-apps) too.

## Branch
The [Quickstart](/get_started/quickstart#_1-install-the-framework-via-abapgit) lists the tag to pull for each branch:

| Branch    | System                |
|-----------| ----------------------------|
| main     | S/4 Private Cloud, S/4 On-Premise, R/3 NetWeaver ≥7.50 |
| cloud    | S/4 Public Cloud, BTP ABAP Environment |
| 702  |  R/3 NetWeaver 7.02 to 7.4x   |

The sample repositories and most add-ons have a `702` branch as well.

## Installation
Follow the [Quickstart](/get_started/quickstart) with two adjustments:
1. Pull the `X.Y.Z-702` tag with abapGit, not the `702` branch: the branch is force-pushed on every rebuild. abapGit itself is 7.02-compatible
2. Activate the ICF node `/sap/bc/z2ui5` in `SICF`; it comes with the pull. A node of your own also works, with the handler class of the [Quickstart](/get_started/quickstart#a-node-of-your-own)

Then open the node in the browser. The branch brings no BSP for the Fiori Launchpad: that app needs a newer UI5 than these releases ship.

To call these apps from a newer system, use the [RFC Connector](/advanced/rfc) or the [HTTP Connector](/advanced/http).

## Your Own Apps
An app written in 7.50 syntax does not activate on an older release. Write it in 7.02 syntax, or downport it with [abaplint](https://abaplint.org). A project made from the [app-template](/advanced/working_off_stack) has the configuration for it, `.github/abaplint/abap_702.jsonc`:

```sh
node scripts/check-702.mjs                             # does the app downport? changes nothing
npx abaplint --fix .github/abaplint/abap_702.jsonc     # downport, on a copy of the repository only
```

The second command rewrites every file under `src/`. Run it on a copy and pull the result into the 7.02 system, never commit it over your source.

## How It Works
A GitHub Actions workflow **generates** the `702` branch from `main` whenever the ABAP sources or the downport tooling change. It runs [abaplint](https://abaplint.org)'s downport rule (`abaplint --fix` with a 7.02 configuration), which rewrites newer syntax, for example:

- inline declarations `DATA(x) = ...` → separate `DATA` statements
- constructor expressions (`VALUE #( )`, `NEW #( )`, `CONV #( )`) → classic statements
- `xsdbool( )` → `boolc( )`
- a method call as a condition, `IF client->check_on_init( ).` → `IF client->check_on_init( ) IS NOT INITIAL.`
- string templates → concatenation where needed

Further rewrites follow, such as replacing exception types that old releases lack. Apart from the missing BSP, the branch has the features of `main`. Every pull request runs the same downport (`npm run downport`), so `main` stays downportable.

## Why abap2UI5 Is Downportable
Four rules keep the code portable from ABAP 7.02 to ABAP Cloud. They work for any abapGit project that has to run on both:

**1. Only basic technology.** No OData services, CDS views or EML, which older ECCs lack, and no statement ABAP Cloud forbids. Communication needs only a plain HTTP service, created in `SICF` on-premise and in Eclipse in the cloud.

**2. Few SAP dependencies.** SAP APIs like `/UI2/CL_JSON` or function modules may be missing or behave differently on a release. abap2UI5 uses open-source projects instead where possible, above all [ajson](/technical/tools/ajson) for JSON, bundled under the `z2ui5` namespace. [dotabap.org](https://dotabap.org) lists more such projects.

**3. Version-independent code.** Where SAP offers a different API per language version, e.g. for UUIDs, a dynamic call uses the new API in ABAP for Cloud and the classic one in Standard ABAP. The code then has no syntax error on either side.

**4. Downportable syntax.** Only 7.50 syntax that abaplint can rewrite for 7.02.

## Background
How the downport came about: [Running abap2UI5 on older R/3 Releases](https://www.linkedin.com/pulse/running-abap2ui5-older-r3-releases-downport-compatibility-abaplint-mjkle).
