---
outline: [2, 4]
description: Set the UI5 theme of abap2UI5 apps in the user exit - the available themes, how an end user overrides it, and custom themes.
---
# Theme

The theme defines the look of every UI5 control — colors, fonts, paddings, spacings. Set it in the [user exit](/configuration/setup):

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    cs_config-theme = `sap_horizon_dark`.

ENDMETHOD.
```

The default is `sap_horizon`. In the launchpad, the theme is the launchpad's and this field has no effect.

## Available Themes

Themes shipped with current UI5 versions:

| Theme name           | Description                          |
|----------------------|--------------------------------------|
| `sap_horizon`        | Default Horizon (light)              |
| `sap_horizon_dark`   | Horizon dark                         |
| `sap_horizon_hcb`    | Horizon high-contrast black          |
| `sap_horizon_hcw`    | Horizon high-contrast white          |
| `sap_fiori_3`        | Quartz Light (previous default)      |
| `sap_fiori_3_dark`   | Quartz Dark                          |
| `sap_fiori_3_hcb`    | Quartz high-contrast black           |
| `sap_fiori_3_hcw`    | Quartz high-contrast white           |

The Horizon themes, the default among them, need UI5 1.102 or later. On an older release, set a Quartz theme such as `sap_fiori_3`. That applies to 1.71, the oldest supported release, and to an old UI5 a system serves itself. UI5 there has no fallback for a `sap_` theme it does not ship. With a Horizon theme the page would load no theme stylesheet, and the controls would render unstyled.

The current catalog is the official [list of available themes](https://ui5.sap.com/#/topic/da0d2e78e5414e199507cd6365d3add2).

## End-User Override

The user can override the theme at runtime with the URL parameter `sap-ui-theme`:

```
…/sap/bc/z2ui5?app_start=zcl_my_app&sap-ui-theme=sap_horizon_dark
```

## Custom Themes

For brand-specific colors, fonts or logos use the SAP UI Theme Designer to generate a self-contained theme. Host it on your SAP system or any web server, then set `cs_config-theme` to its theme ID. UI5 looks for the theme next to its own, under the bootstrap `src` — if yours lives elsewhere, name its location in the [bootstrap attribute](/configuration/setup/bootstrap_attributes) `data-sap-ui-themeroots`, as JSON: `{"my_theme": "https://themes.example.com/ui5"}`. A theme on another host is also a host the page's Content Security Policy has to allow: add it to `style-src` and `img-src` in your exit — see [Customizing the CSP](/configuration/security#customizing-the-csp).

Background: the official [theming documentation](https://ui5.sap.com/#/topic/497c27a8ee26426faacd2b8a1751794a).
