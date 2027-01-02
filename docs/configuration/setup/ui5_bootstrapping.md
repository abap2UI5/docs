---
outline: [2, 4]
description: Where abap2UI5 loads UI5 from - the bootstrap URL in the user exit, the OpenUI5 and SAPUI5 sources, and how to pin a version.
---
# Bootstrapping

The bootstrap URL decides which UI5 version a page loads, and from where: a CDN or your own server. Set it in the [user exit](/configuration/setup) to pin a version, to switch to SAPUI5 or to serve UI5 yourself.

## Pick a Bootstrap Source

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    cs_config-src = `https://ui5.sap.com/1.120.0/resources/sap-ui-core.js`.

ENDMETHOD.
```

Without an override, abap2UI5 loads the latest OpenUI5. For production, see [Pinning a Version](#pinning-a-version).

The default Content Security Policy allows your own system and the hosts in the table below. Add any other host to it in the same method, or the page stays blank: see [Customizing the CSP](/configuration/security#customizing-the-csp).

::: warning ABAP Cloud
In ABAP Cloud the default is the latest SAPUI5, because the platform's own Content Security Policy refuses the OpenUI5 CDN. How to allow another host is on [ABAP Cloud](/configuration/abap_cloud#the-ui5-bootstrap).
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
The default Content Security Policy carries no `'unsafe-eval'`. Only a popup on UI5 `1.71` to `1.82` that names a module not loaded yet needs it: see [Older releases](/configuration/security#older-releases-switching-unsafe-eval-on).
:::

### OpenUI5 vs SAPUI5

- **OpenUI5** (`sdk.openui5.org`) is the Apache-licensed open-source subset of UI5. It contains all libraries a typical abap2UI5 app uses: `sap.m`, `sap.ui.core`, `sap.ui.layout`, `sap.ui.table`, `sap.ui.unified`, `sap.uxap`, `sap.f`, `sap.tnt`.
- **SAPUI5** (`ui5.sap.com`) is the SAP-licensed superset. It adds e.g. `sap.ui.comp` (Smart Controls, `ValueHelpDialog`), `sap.viz` (`VizFrame` charts), `sap.ui.richtexteditor` (`RichTextEditor`), `sap.ui.export` (spreadsheet export), `sap.suite.ui.commons`, `sap.ui.generic.app` and the Fiori Elements floorplans.

Stay on `sdk.openui5.org` unless the app needs a library only SAPUI5 has.

### Pinning a Version

Pin the version for productive apps, with a version in the URL (`/1.120.0/`). Without one the CDN serves the newest release, and a change in it can break the app.

The CDN drops old versions, and a pinned URL then answers 404, as `https://ui5.sap.com/1.116.0/…` does. Pin a release that is still in maintenance, and check the URL when you update abap2UI5.

### Cache-Buster

With `sap-ui-cachebuster` in the URL, the browser loads UI5 again whenever SAP releases a new build. Use it when you stay on the latest release on purpose.

### Local Hosting

A system with the UI5 ABAP repository (`/sap/public/bc/ui5_ui5/resources/`) can serve UI5 itself: no internet access needed, but the Basis team has to keep the UI5 version current. That version decides which controls an app can use: see [UI5 Version](/configuration/ui5_versions).

## See Also

- Official SAP documentation on [bootstrapping](https://ui5.sap.com/#/topic/a04b0d10fb494d1cb722b9e341b584ba) and on [loading UI5 from the CDN](https://ui5.sap.com/#/topic/2d3eb2f322ea4a82983c1c62a33ec4ae).
- [Bootstrap Attributes](/configuration/setup/bootstrap_attributes) — how to add extra `data-sap-ui-*` parameters next to `src`.
