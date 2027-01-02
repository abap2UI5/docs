---
outline: [2, 4]
description: Add your own CSS to an abap2UI5 page with styles_css in the user exit, use the class in a view, and when custom CSS is worth it.
---
# Style / CSS

abap2UI5 writes the string in `cs_config-styles_css` into a `<style>` block in the page `<head>`, in addition to the theme. It applies to every app of the system, but only on the page the HTTP endpoint generates: in the launchpad, load a stylesheet through the [customer extension](/advanced/extensibility/custom_control) instead.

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

The `class` lands on the control's outermost element, and a rule there loses wherever the theme styles an element inside it. A button's text color is set on its inner element, so `.myRedButton { color: red; }` alone leaves the text as it was; the rule above therefore reaches into the button through an internal class (the tips below say what that costs). The same goes for the page: `body { background-color: … }` loses to the theme's `.sapUiBody` rule, and an `App` paints the theme's background over the body anyway.

## When to Use Custom CSS

Use it for spacing, colors or fonts that no control property offers. For corporate fonts, brand colors or a logo, prefer a theme built with the UI Theme Designer: it survives UI5 upgrades, see [Custom Themes](/configuration/setup/theme#custom-themes).

## Tips

- Selectors that target UI5 internals (`.sapMBtn`, `.sapUiTableCell`, …) are not part of UI5's public API and may change between versions.
- Wrap rules in a parent class (e.g. `.myApp .sapMTitle`) to limit their reach.
- Inside ABAP string templates (`| … |`), the curly braces `{` and `}` must be escaped as `\{` and `\}`. A backtick literal needs no escaping.
- The Content-Security-Policy blocks a font or an image from a host it does not list: add the host in the same exit method, see [Customizing the CSP](/configuration/security#customizing-the-csp).

The UI5 rules for CSS are on [CSS Styling Issues](https://ui5.sap.com/#/topic/9d87f925dfbb4e99b9e2963693aa00ef).
