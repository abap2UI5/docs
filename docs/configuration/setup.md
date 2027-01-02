---
outline: [2, 4]
description: The user exit z2ui5_if_ui5_exit that shapes the start page abap2UI5 generates - UI5 bootstrap source and version, theme, CSP and the other settings of the page abap2UI5 serves.
---
# Setup

abap2UI5 generates the `index.html` of a UI5 application — UI5 bootstrap, theme, UI5 version — on every page load. To change what ends up in it, implement the `z2ui5_if_ui5_exit` interface in an ABAP class of your own. Activate it and reload the page, there is nothing to register:

```abap
CLASS zcl_a2ui5_user_exit DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_ui5_exit.

ENDCLASS.

CLASS zcl_a2ui5_user_exit IMPLEMENTATION.

  METHOD z2ui5_if_ui5_exit~set_config_http_get.
    cs_config-theme = `sap_horizon_dark`.
  ENDMETHOD.

  METHOD z2ui5_if_ui5_exit~set_config_http_post.
    " the roundtrips - an empty implementation is fine
  ENDMETHOD.

ENDCLASS.
```

- `cs_config` arrives filled with the defaults: set only what you want to change.
- `set_config_http_get` runs for the page and, for the response headers, on every other request too. Keep it cheap.
- Implement `set_config_http_post` too, even empty. What it configures is on [User Exits](/advanced/extensibility/user_exits).
- Keep it to one exit class per system: of several, only the first by name runs.

These settings shape the page the HTTP endpoint generates. In the launchpad, in the BSP `Z2UI5` and on a page that embeds abap2UI5, UI5, its theme and the CSS come from that page, and the fields below have no effect.

## What You Can Configure

| Page                                                              | Field on `cs_config`         | Affects in `index.html` |
|-------------------------------------------------------------------|------------------------------|-------------------------|
| [Theme](/configuration/setup/theme)                               | `theme`                      | `data-sap-ui-theme` on the bootstrap script |
| [Bootstrapping](/configuration/setup/ui5_bootstrapping)           | `src`                        | `src` of the bootstrap script (UI5 version + delivery channel) |
| [Bootstrap Attributes](/configuration/setup/bootstrap_attributes) | `t_add_config`               | Additional `data-sap-ui-*` attributes |
| [Style / CSS](/configuration/setup/style_css)                     | `styles_css`                 | Inline `<style>` block in the page `<head>` |
| [Language](/configuration/setup/logon_language)                   | URL parameter `sap-language` | SAP session language + UI5 locale |

Security-relevant headers and the Content Security Policy meta tag are configured separately — see [Security](/configuration/security).

The tab title is **not** on this list. The generated page always carries `<title>abap2UI5</title>`; the running app sets the title the user sees with the `set_title` frontend event — see [Title](/cookbook/browser_interaction/title).

## See Also

- Official SAP documentation on [UI5 bootstrapping](https://ui5.sap.com/#/topic/a04b0d10fb494d1cb722b9e341b584ba) and [configuration options](https://ui5.sap.com/#/topic/91f2d03b6f4d1014b6dd926db0e91070).
- The [User Exit](/advanced/extensibility/user_exits) page documents both methods and every field of `z2ui5_if_ui5_exit`.
