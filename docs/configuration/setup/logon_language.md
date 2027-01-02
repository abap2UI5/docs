---
outline: [2, 4]
description: Which language an abap2UI5 app runs in - the SAP logon language, and the URL parameters sap-language and sap-ui-language that override backend and UI5 locale.
---
# Logon Language

An abap2UI5 app has two languages. ABAP texts - text elements, message classes, CDS labels - come in the logon language of the SAP session. UI5 formats dates and numbers, and labels its controls, in a locale it takes from the browser. Most apps need no configuration.

## Override the Backend Language

Append the URL parameter `sap-language` to log on in a specific language:

```
…/sap/bc/z2ui5?app_start=zcl_my_app&sap-language=EN
…/sap/bc/z2ui5?app_start=zcl_my_app&sap-language=DE
```

The value is a two-character ISO 639-1 language code, e.g. `EN`, `DE`, `FR`, `JA` (SAP's internal one-character language keys also work). UI5 reads the same parameter: date and number formats and the texts of the controls follow it too.

## Override the UI5 Frontend Locale

The UI5 locale decides date and number formats, control labels ("Search", "Cancel", …) and the calendar week. To set it without changing the SAP logon language, use `sap-ui-language`:

```
…/sap/bc/z2ui5?app_start=zcl_my_app&sap-ui-language=de
```

Do not combine the two: in current UI5 versions `sap-language` then decides the locale, in UI5 1.71 `sap-ui-language` does.

## Forcing the Frontend Locale at Startup

To set the UI5 locale for every user, use the [bootstrap attribute](/configuration/setup/bootstrap_attributes). Both URL parameters above override it:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    cs_config-t_add_config = VALUE #(
      ( n = `data-sap-ui-language` v = `en` ) ).

ENDMETHOD.
```

## See Also

- [SAP URL parameter reference](https://help.sap.com/doc/saphelp_nw75/7.5.5/en-US/8b/46468c433b40c3b87b2e07f34dea1b/content.htm?no_cache=true) — full list of supported parameters.
- Official UI5 documentation on [language and locale](https://ui5.sap.com/#/topic/91f21f176f4d1014b6dd926db0e91070).
