---
outline: [2, 4]
description: Where abap2UI5 loads UI5 from - the bootstrap URL in the user exit, the OpenUI5 and SAPUI5 sources, and how to pin a version.
---
# Bootstrapping

Bootstrapping loads the UI5 runtime into the browser. abap2UI5 generates a `<script src="…/sap-ui-core.js">` tag in the page `<head>`. Its URL decides which UI5 version is loaded, from which source (CDN or your own server), and whether the cache-buster is active.

## Pick a Bootstrap Source

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    cs_config-src = `https://ui5.sap.com/1.120.0/resources/sap-ui-core.js`.

ENDMETHOD.
```

Without an override, abap2UI5 uses the OpenUI5 cache-buster URL: the latest OpenUI5 build. For production, see [Pinning a Version](#pinning-a-version). The default Content Security Policy allows your own system and the hosts in the table below. A source on any other host has to be added to it in the same method, or the page stays blank: see [Customizing the CSP](/configuration/security#customizing-the-csp).

::: warning ABAP Cloud
In ABAP Cloud the default is `https://ui5.sap.com/resources/sap-ui-cachebuster/sap-ui-core.js` — SAPUI5 latest: the platform's own Content Security Policy refuses the OpenUI5 CDN. Why, and how to allow another host, is on [ABAP Cloud](/configuration/abap_cloud#the-ui5-bootstrap).
:::

## Common Sources

| URL                                                                       | When to use it |
|---------------------------------------------------------------------------|----------------|
| `https://sdk.openui5.org/resources/sap-ui-cachebuster/sap-ui-core.js`     | OpenUI5 latest, cache-buster enabled — the abap2UI5 default |
| `https://ui5.sap.com/resources/sap-ui-cachebuster/sap-ui-core.js`         | SAPUI5 latest, cache-buster enabled — the abap2UI5 default in ABAP Cloud |
| `https://sdk.openui5.org/1.120/resources/sap-ui-core.js`                  | OpenUI5, pinned to a release — the newest patch of it, the only one this CDN keeps |
| `https://ui5.sap.com/resources/sap-ui-core.js`                            | SAPUI5 latest |
| `https://ui5.sap.com/1.120.0/resources/sap-ui-core.js`                    | SAPUI5, pinned version |
| `https://sapui5.hana.ondemand.com/1.120.0/resources/sap-ui-core.js`       | SAPUI5 legacy host name (still works, but `ui5.sap.com` is the preferred alias) |
| `/sap/public/bc/ui5_ui5/resources/sap-ui-core.js`                         | Locally hosted UI5 on the same SAP system |
| `https://ui5.sap.com/1.71/resources/sap-ui-core.js`                       | Oldest supported version |

::: tip CSP and older releases
The default Content Security Policy carries no `'unsafe-eval'`; UI5 bootstraps and runs without it from `1.84` on, and `1.71` does too, unless a popup names a module it has not loaded yet. Only then does an old release need it switched on in the user exit — see [Older releases](/configuration/security#older-releases-switching-unsafe-eval-on).
:::

### OpenUI5 vs SAPUI5

- **OpenUI5** (`sdk.openui5.org`) is the Apache-licensed open-source subset of UI5. It contains all libraries a typical abap2UI5 app uses: `sap.m`, `sap.ui.core`, `sap.ui.layout`, `sap.ui.table`, `sap.ui.unified`, `sap.uxap`, `sap.f`, `sap.tnt`.
- **SAPUI5** (`ui5.sap.com`) is the SAP-licensed superset. It adds e.g. `sap.ui.comp` (Smart Controls, `ValueHelpDialog`), `sap.viz` (`VizFrame` charts), `sap.ui.richtexteditor` (`RichTextEditor`), `sap.ui.export` (spreadsheet export), `sap.suite.ui.commons`, `sap.ui.generic.app` and the Fiori Elements floorplans.

Stay on `sdk.openui5.org` unless the app needs a `sap.ui.comp.*` control or another SAPUI5-only library: OpenUI5 cannot load their controls.

### Pinning a Version

A version in the URL (`/1.120.0/`) keeps your app stable when SAP ships a new patch. Without one the CDN serves the current "evergreen" release, which can break the app the next time SAP rolls out a change. Pin the version for productive apps.

A pinned URL does not last forever: the CDN drops versions, and the URL then answers 404 — `https://ui5.sap.com/1.116.0/…` does today. Pin a release that is still in maintenance, and check the URL when you update abap2UI5.

### Cache-Buster

URLs containing `sap-ui-cachebuster` append a versioned token to every asset URL, so the browser cache is invalidated whenever SAP releases a new build. Use it when you stay on the latest release on purpose.

### Local Hosting

A gateway with the UI5 ABAP repository (`/sap/public/bc/ui5_ui5/resources/`) installed can serve UI5 from your own SAP system instead of a CDN: faster on the intranet, usable offline and without external dependency, but a basis admin has to keep the UI5 version current. Which release that is decides which controls an app can use — see [UI5 Version](/configuration/ui5_versions).

## See Also

- Official SAP documentation on [bootstrapping](https://ui5.sap.com/#/topic/a04b0d10fb494d1cb722b9e341b584ba) and on [loading UI5 from the CDN](https://ui5.sap.com/#/topic/2d3eb2f322ea4a82983c1c62a33ec4ae).
- [Bootstrap Attributes](/configuration/setup/bootstrap_attributes) — how to add extra `data-sap-ui-*` parameters next to `src`.
