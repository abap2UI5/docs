---
outline: [2, 4]
description: The data-sap-ui attributes abap2UI5 writes into the UI5 bootstrap tag by default, and how to add more with t_add_config in the user exit.
---
# Bootstrap Attributes

The UI5 bootstrap script tag in `index.html` accepts `data-sap-ui-*` attributes — they control asynchronous loading, the compatibility version, clickjacking protection, locale, preloaded libraries and more. abap2UI5 sets these defaults:

```html
<script id="sap-ui-bootstrap"
        src="…/sap-ui-core.js"
        data-sap-ui-theme="sap_horizon"
        data-sap-ui-resourceroots='{ "z2ui5": "./", "abap2ui5.page": "./" }'
        data-sap-ui-oninit="onInitComponent"
        data-sap-ui-compatVersion="edge"
        data-sap-ui-async="true"
        data-sap-ui-frameOptions="trusted"
        data-sap-ui-bindingSyntax="complex"
        data-sap-ui-libs="sap.m">
</script>
```

## Add Attributes

To add an attribute, append a row to `cs_config-t_add_config`. Each row adds one `name='value'` pair to the script tag:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    cs_config-t_add_config = VALUE #(
      ( n = `data-sap-ui-libs`         v = `sap.m,sap.ui.table` )
      ( n = `data-sap-ui-language`     v = `en` ) ).

ENDMETHOD.
```

- **The defaults above cannot be overridden here.** The rows are appended after them, and a browser keeps the first of two attributes with the same name. The theme and the source have fields of their own, `cs_config-theme` and `cs_config-src`.
- **`data-sap-ui-libs` is the exception.** The framework leaves its `sap.m` out when a row of yours names libraries, directly or inside `data-sap-ui-config`. So keep `sap.m` in your list.
- **The value is escaped for you.** A row whose name is not a valid attribute name, with a blank in it for example, is left out without an error.

## Useful Attributes

| Attribute                       | Purpose |
|---------------------------------|---------|
| `data-sap-ui-libs`              | Comma-separated list of UI5 libraries to preload (e.g. `sap.m,sap.ui.table`). Each one delays the start and saves the load when a view first uses it. abap2UI5 sets `sap.m` from 1.151.0 on. |
| `data-sap-ui-language`          | UI5 locale; overrides the browser language, and loses to the URL parameter `sap-language`. See [Language](/configuration/setup/logon_language). |
| `data-sap-ui-compatVersion`     | Compatibility version, controls UI5 behavior for deprecated APIs. Set to `edge` by abap2UI5 — fixed. |
| `data-sap-ui-async`             | Asynchronous module loading. Set to `true` by abap2UI5 — fixed. |
| `data-sap-ui-preload`           | How libraries are preloaded. Not needed: with `data-sap-ui-async="true"`, the default `auto` loads them asynchronously. |
| `data-sap-ui-themeroots`        | Where a custom theme is loaded from. See [Custom Themes](/configuration/setup/theme#custom-themes). |
| `data-sap-ui-frameOptions`      | Clickjacking protection: `trusted`, `allow`, `deny`. Set to `trusted` by abap2UI5 — fixed. |
| `data-sap-ui-allowlistService`  | Endpoint for the URL allowlist service. UI5 1.85 and later; before 1.85 the attribute is `data-sap-ui-whitelistService`, and the new name is ignored. |
| `data-sap-ui-bindingSyntax`     | Binding syntax: `complex` or `simple`. Set to `complex` by abap2UI5 — fixed, and its expressions require it. |
| `data-sap-ui-resourceroots`     | Resource roots for custom libraries. Set by abap2UI5 (`z2ui5` and `abap2ui5.page`) — fixed; your own controls load through the reserved [`z2ui5_ccc` root](/advanced/extensibility/custom_control) instead. |

## See Also

- Official UI5 [configuration options and URL parameters reference](https://ui5.sap.com/#/topic/91f2d03b6f4d1014b6dd926db0e91070) — every supported attribute.
- [Bootstrapping](/configuration/setup/ui5_bootstrapping) — how to change the bootstrap script source.
