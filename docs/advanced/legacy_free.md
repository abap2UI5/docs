---
outline: [2, 4]
description: The legacy-free variant of the abap2UI5 frontend - bootstrapped from OpenUI5's legacy-free distribution, what that distribution leaves out, and why there is no build of it to install at the moment.
---
# UI5 Legacy-Free

There is **no legacy-free build of the abap2UI5 frontend to install** at the
moment. Until 2026-11 the frontend had such a variant, bootstrapped from the
legacy-free distribution of OpenUI5 - the build without `jQuery.sap.*`,
synchronous APIs and the other deprecated globals.

## What is UI5 Legacy-Free?

`*-legacy-free` is a parallel distribution of OpenUI5/SAPUI5 (starting with the
1.136.x line) that ships the same controls and APIs as the regular 1.x build
with everything deprecated removed:

- `jQuery.sap.*` and `sap.ui.getCore()`
- synchronous module loading (`sap.ui.requireSync`, sync XHR)
- the global view and controller factories
- the jQuery bundled into the core
- the compatibility shims that 1.x kept for backwards compatibility

UI5 2.x enforces this surface, so the legacy-free build previews it on a 1.x
release. The `UI5_2X` check of the framework's CI holds the abap2UI5 frontend
and its custom controls to that surface.

## Installation

The variant shipped as the branches `standard_v2` and `cloud_v2` of
abap2UI5/frontend, a repository that is retired: from 1.151.0 (2026-11-25) on,
the BSP and the cloud app are part of abap2UI5 itself
([Deployment Scenarios](/configuration/installation#frontend-branches)). The v2
branches are no longer built.

An installation that pulled `standard_v2` or `cloud_v2` switches the way every
frontend branch does
([Coming from the frontend repository](/configuration/installation#frontend-branches)).
It then runs the classic UI5 build again.

## Learn More

- [Available OpenUI5 versions](https://sdk.openui5.org/versionoverview.html) (incl. `*-legacy-free` builds)
- [Explore SAPUI5/OpenUI5 1.136.x-legacy-free (SAP Community)](https://community.sap.com/t5/technology-blog-posts-by-sap/explore-sapui5-openui5-1-136-x-legacy-free/ba-p/14103271)
- [Adapt your app to SAPUI5 2.x (SAP Community)](https://community.sap.com/t5/technology-blog-posts-by-sap/adapt-your-app-to-sapui5-2-x-make-an-impact-by-joining-our-cei-project/ba-p/13722775)
