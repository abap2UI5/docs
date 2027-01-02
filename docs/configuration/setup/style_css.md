---
outline: [2, 4]
description: Add your own CSS to an abap2UI5 page with styles_css in the user exit, use the class in a view, and when custom CSS is worth it.
---
# Style / CSS

Put your own CSS into `cs_config-styles_css` in the [user exit](/configuration/setup). abap2UI5 writes it into a `<style>` block of the page, for every app of the system. In the launchpad it has no effect: load a stylesheet through the [customer extension](/advanced/extensibility/custom_control) there.

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    cs_config-styles_css =
      |.myRedButton .sapMBtnContent \{ color: red; font-weight: bold; \}|.

ENDMETHOD.
```

In the XML view, reference the class via the `class` property:

```abap
    )->tag( `Button`
        )->a( n = `text`  v = `Delete`
        )->a( n = `class` v = `myRedButton` )
```

Two rules that have no visible effect:

- `.myRedButton { color: red; }`: the `class` lands on the control's outermost element, but the theme sets the text color on an inner one. The rule above therefore names the internal class `.sapMBtnContent` as well.
- `body { background-color: … }`: the theme's `.sapUiBody` rule wins, and an `App` paints the theme's background over the body.

## Color a Table Cell from Data

A `class` on a control colors the control, not the cell around it. Write the value into the page with `customData` and let CSS select the cell:

```abap
)->ele( `Text`
    )->a( n = `text` v = `{TITLE}`
    )->ele( `customData`
        )->tag( n = `CustomData` ns = `core`
            )->a( n = `key`        v = `color`
            )->a( n = `value`      v = `{COLOR}`
            )->a( n = `writeToDom` b = abap_true
    )->end(
)->end(
```

```css
td:has([data-color="red"]) { background-color: red; }
```

The view declares `xmlns:core` as `sap.ui.core`. Sample `Z2UI5_CL_SMP_APP_305` is the complete app. For a status, prefer [Status Colors](/cookbook/model/tables#status-colors): they follow the theme.

## When to Use Custom CSS

Use it for spacing, colors or fonts that no control property offers. For corporate fonts, brand colors or a logo, prefer a theme built with the UI Theme Designer: it survives UI5 upgrades, see [Custom Themes](/configuration/setup/theme#custom-themes).

## Tips

- Selectors that target UI5 internals (`.sapMBtn`, `.sapUiTableCell`, …) are not part of UI5's public API and may change between versions.
- Wrap rules in a parent class (e.g. `.myApp .sapMTitle`) to limit their reach.
- Inside ABAP string templates (`| … |`), the curly braces `{` and `}` must be escaped as `\{` and `\}`. A backtick literal needs no escaping.
- The Content-Security-Policy blocks a font or an image from a host it does not list: add the host in the same exit method, see [Customizing the CSP](/configuration/security#customizing-the-csp).

The UI5 rules for CSS are on [CSS Styling Issues](https://ui5.sap.com/#/topic/9d87f925dfbb4e99b9e2963693aa00ef).
