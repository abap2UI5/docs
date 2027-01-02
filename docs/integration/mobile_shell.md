---
outline: [2, 4]
description: The abap2UI5 native mobile shell - a proof of concept that runs abap2UI5 apps in a generic iOS and Android app built for the SAP mobile stack. With a bridge to the camera, and the NativeBridgeScan control that uses it.
---
# Native Mobile Shell

[abap2UI5-addons/embed-mobile](https://github.com/abap2UI5-addons/embed-mobile) runs abap2UI5
apps in a native app on iOS and Android. The app is a generic shell: it knows
one URL and shows the regular abap2UI5 frontend in a webview. A small bridge
gives the page the native barcode scanner, push notifications and the biometric
unlock. Every screen comes from the ABAP class, so a change to an app needs no
new release in an app store.

::: info Preview — proof of concept
The shell is a proof of concept without releases. The onboarding flow of the SAP
BTP SDK and push notifications need accounts with SAP, Google and Apple. The
[PLAN.md](https://github.com/abap2UI5-addons/embed-mobile/blob/main/PLAN.md) has the
state of every phase.
:::

## Where It Fits

There are two ways to bring an abap2UI5 app to a phone:

| | |
|---|---|
| [Mobile Start](/configuration/mobile_start) | SAP's own app mirrors the tiles of your SAP Build Work Zone site. Available today, without development; the app can use only what a mobile browser offers |
| Native mobile shell | An app of your own on the SAP mobile stack (SAP Mobile Services and the SAP BTP SDK for iOS and Android), with native device features through a bridge |

Both need a connection: abap2UI5 handles every event on the server, so the
offline features of the SAP mobile stack do not apply.

## How It Works

```
device
├── native shell app       onboarding, app lock, push, managed configuration
│   └── webview            the abap2UI5 frontend, loaded from your system
│         └── window.abap2ui5Native   the bridge
└── HTTPS ── SAP Mobile Services ── your ABAP system with abap2UI5
```

The shell injects `window.abap2ui5Native` into the page: device information, a
native toast, the barcode scanner, the push token and a biometric confirmation,
each as a method that returns a promise. In a plain browser the object does not
exist.

## Scanning From ABAP

The custom control `NativeBridgeScan` of
[custom-controls](https://github.com/abap2UI5-addons/custom-controls)
(`z2ui5_cci.cc.NativeBridgeScan`, installed with abapGit next to abap2UI5) is a
button that calls the shell's scanner, writes the result into its bound `value`
and fires `OnScan`. A failed scan fires `OnError`, and so does a canceled one,
with the message `cancelled`.

Outside the shell the button is invisible, so the same view runs in a browser.
With `showInBrowser` it is visible there as well, and a press fires `OnError`.
The core's own `z2ui5.cc.NativeBridgeScan` was removed after 1.153.0
([Deprecations](/resources/deprecations#bridge-controls)).

With ``a( n = `xmlns:cci` v = `z2ui5_cci.cc` )`` on the view:

```abap
page->tag( n = `NativeBridgeScan` ns = `cci`
    )->a( n = `text`    v = `Scan Barcode`
    )->a( n = `value`   v = client->_bind( scanned )
    )->a( n = `OnScan`  v = client->_event( val = `SCANNED` arg = `${$parameters>/value}` )
    )->a( n = `OnError` v = client->_event( val = `SCAN_ERROR` arg = `${$parameters>/message}` ) ).
```

For a complete app, see `z2ui5_cl_mobile_poc` in the repository's `abap/src`. It
needs the tag `1.153.0` of custom-controls or later, installed first.

## Distribution

On a managed device, the shell takes the abap2UI5 URL, a forced app lock and
screenshot protection from the managed configuration of your device management.
On any other device the user scans a QR code with the URL on Android, or types
the address on iOS. The repository's
[distribution guide](https://github.com/abap2UI5-addons/embed-mobile/blob/main/docs/DISTRIBUTION.md)
has the details and the checklist for production.
