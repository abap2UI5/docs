---
outline: [2, 4]
description: Which UI5 distribution and version the abap2UI5 frontend loads - OpenUI5, SAPUI5, UI5 2.x and the legacy-free build - and how an app reads the running version and distribution from client->get( )-s_ui5.
---
# UI5 Versions
abap2UI5 runs on UI5 1.71 and later. Which distribution and version a page loads is set in the [bootstrapping](/configuration/setup/ui5_bootstrapping); in the launchpad it is the launchpad's. An app can read both at run time.

## OpenUI5
The open-source version, and the default of abap2UI5 on Standard ABAP. It has fewer controls than SAPUI5 but suits most apps; most samples run on it.

## UI5
SAPUI5 is the full distribution SAP delivers, and the default of abap2UI5 on ABAP Cloud. To load the other one, change the [bootstrap source](/configuration/setup/ui5_bootstrapping); what SAPUI5 adds is on [OpenUI5 vs SAPUI5](/configuration/setup/ui5_bootstrapping#openui5-vs-sapui5).

## UI5 2.x
The next major version of UI5, with the deprecated APIs removed. The framework's CI checks that the frontend uses none of them; the views of your apps are not part of that check.

## Legacy-Free
OpenUI5's legacy-free distribution is a preview of UI5 2.x, without jQuery dependencies and synchronous APIs. abap2UI5 has no build for it to install at the moment. See [UI5 Legacy-Free](/advanced/legacy_free).

## Release-Specific
Some controls and properties need a newer UI5 release than 1.71. Check those your app uses against the UI5 version your system loads.

## Reading the UI5 Version at Runtime
`client->get( )-s_ui5` returns the version, build, distribution and theme the page runs on:

```abap
DATA(ui5) = client->get( )-s_ui5.

DATA(version)         = ui5-version.           " e.g. `1.141.0`
DATA(build_timestamp) = ui5-build_timestamp.
DATA(gav)             = ui5-gav.               " group, artifact, version
DATA(theme)           = ui5-theme.             " e.g. `sap_horizon`
```

The frontend loads these details asynchronously. After a page load the fields can be initial in the first roundtrip, under `check_on_init( )`. Once they have arrived, every later roundtrip has them.

## OpenUI5 or SAPUI5
The field `gav` starts with `com.sap.ui5` on SAPUI5 and with `com.sap.openui5` on OpenUI5. Read it in an event handler: at the start of the app it can still be initial.

```abap
IF client->check_on_event( `SHOW_UI5` ).

  DATA(ui5) = client->get( )-s_ui5.

  DATA(text) = COND string(
    WHEN ui5-gav IS INITIAL          THEN |UI5 distribution unknown ({ ui5-version })|
    WHEN ui5-gav CS `com.sap.ui5`    THEN |SAPUI5 is running ({ ui5-version })|
    ELSE                                  |OpenUI5 is running ({ ui5-version })| ).

  client->message_box_display( text ).

ENDIF.
```

::: tip
`gav` is also empty when `VersionInfo.load()` fails on the frontend. Treat an initial `gav` as *unknown*, not as OpenUI5.
:::
