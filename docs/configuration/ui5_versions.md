---
outline: [2, 4]
description: Which UI5 distribution and version the abap2UI5 frontend loads - OpenUI5, SAPUI5, UI5 2.x and the legacy-free build - and how an app reads the running version and distribution from client->get( )-s_ui5.
---
# UI5 Versions
The abap2UI5 frontend runs on UI5, which ships in several distributions and versions. Which one is loaded is set in the [bootstrapping](/configuration/setup/ui5_bootstrapping), as for any other UI5 app on your system.

## OpenUI5
OpenUI5 is the open-source version of UI5. It has fewer controls than the full UI5 framework but suits most apps; most samples run on it.

## UI5
UI5 (also called SAPUI5) is the full, SAP-delivered distribution, preinstalled on every ABAP system from a certain release onward. abap2UI5 bootstraps OpenUI5 by default, SAPUI5 on ABAP Cloud — switch the [bootstrap source](/configuration/setup/ui5_bootstrapping) to load the other.

## UI5 2.x
UI5 2.x is the next major version of UI5, with the deprecated APIs removed. The framework's CI holds the frontend to it on every change: nothing in it may use an API that 2.x removes.

## Legacy-Free
OpenUI5's legacy-free distribution removes deprecated features such as jQuery dependencies and synchronous APIs, as a preview of the UI5 2.x API surface. A frontend variant based on it was delivered until 2026-11 and has no build to install at the moment. See [UI5 Legacy-Free](/advanced/legacy_free).

## Release-Specific
Some controls and properties are only available on specific UI5 releases. The framework and its samples support many UI5 versions; for your own apps, check compatibility with the UI5 version your system uses.

## Reading the UI5 Version at Runtime
`client->get( )-s_ui5` returns the UI5 details, for version-dependent branching or for logging which build a user runs on. No custom control or extra event is needed:

```abap
DATA(ui5) = client->get( )-s_ui5.

DATA(version)         = ui5-version.           " e.g. `1.141.0`
DATA(build_timestamp) = ui5-build_timestamp.
DATA(gav)             = ui5-gav.               " group, artifact, version
DATA(theme)           = ui5-theme.             " e.g. `sap_horizon`
```

The frontend loads these details asynchronously and does not hold the first roundtrip back for them. After a page load the fields can therefore be initial in the first roundtrip, under `check_on_init( )`. They arrive with the first roundtrip that finds them loaded, and the backend keeps them for every later one.

## OpenUI5 or SAPUI5
The `gav` (group–artifact–version) field names the loaded distribution: it starts with `com.sap.ui5` on SAPUI5 and with `com.sap.openui5` on OpenUI5. The framework itself detects the distribution by checking whether `gav` contains `com.sap.ui5`. Read it in an event handler rather than at the start of the app, where it can still be initial:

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
`gav` is also empty when `VersionInfo.load()` fails on the frontend. Treat an initial `gav` as *unknown* rather than assuming OpenUI5 — hence the explicit `IS INITIAL` check above.
:::
