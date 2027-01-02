---
outline: [2, 4]
description: The abap2UI5 native mobile shell - a proof of concept that runs abap2UI5 apps in a generic iOS and Android app built for the SAP mobile stack. With a bridge to the camera, and the NativeBridgeScan control that uses it.
---
# Native Mobile Shell

[abap2UI5-addons/embed-mobile](https://github.com/abap2UI5-addons/embed-mobile) runs abap2UI5
apps in a native app on iOS and Android. The app is a generic shell. It knows
one URL and shows the regular abap2UI5 frontend in a webview. It offers the page
a small bridge to what a browser cannot reach: the native barcode scanner, push
notifications, the biometric unlock. Every screen still comes from the ABAP
class, so a change to an app never needs a new release in an app store.

::: info Preview — proof of concept
The shell is a proof of concept, not a product. It has no releases. Parts of it
need accounts with SAP, Google and Apple to switch on: the onboarding flow of
the SAP BTP SDK and push notifications. Its
[PLAN.md](https://github.com/abap2UI5-addons/embed-mobile/blob/main/PLAN.md) has the
state of every phase.
:::

## Where It Fits

There are two ways to bring an abap2UI5 app to a phone:

| | |
|---|---|
| [Mobile Start](/configuration/mobile_start) | SAP's own app mirrors the tiles of your SAP Build Work Zone site. Available today, no development - but the app sees only what a mobile browser sees |
| Native mobile shell | An app of your own, built on the SAP mobile stack (SAP Mobile Services and the SAP BTP SDK for iOS and Android), with native device features through a bridge |

Both are online-only. abap2UI5 sends every event to the server and gets the
next view back, so the offline features of the SAP mobile stack do not
apply; this is a decision, not a gap.

## How It Works

```
device
├── native shell app       onboarding, app lock, push, managed configuration
│   └── webview            the abap2UI5 frontend, loaded from your system
│         └── window.abap2ui5Native   the bridge
└── HTTPS ── SAP Mobile Services ── your ABAP system with abap2UI5
```

The shell injects a small script into the page that defines
`window.abap2ui5Native`: device information, a native toast, the barcode
scanner, the push token and a biometric confirmation, each as a method that
returns a promise. In a plain browser the object does not exist, and an app
falls back to what the browser can do.

## Scanning From ABAP

The custom control `NativeBridgeScan` of
[custom-controls](https://github.com/abap2UI5-addons/custom-controls)
(`z2ui5_cci.cc.NativeBridgeScan`, installed with abapGit next to abap2UI5) is
made for the scanner: a button that calls the shell's scanner, writes the result
into its bound `value` and fires `OnScan`; a canceled or failed scan fires
`OnError`. Outside the shell it renders an invisible placeholder, so the same
view runs unchanged in a browser - `showInBrowser` shows the button anyway, and
a press then fires `OnError`. The core's own `z2ui5.cc.NativeBridgeScan` was
removed after 1.153.0
([Deprecations](/resources/deprecations#bridge-controls)).

With ``a( n = `xmlns:cci` v = `z2ui5_cci.cc` )`` on the view:

```abap
page->tag( n = `NativeBridgeScan` ns = `cci`
    )->a( n = `text`    v = `Scan Barcode`
    )->a( n = `value`   v = client->_bind( scanned )
    )->a( n = `OnScan`  v = client->_event( val = `SCANNED` arg = `${$parameters>/value}` )
    )->a( n = `OnError` v = client->_event( val = `SCAN_ERROR` arg = `${$parameters>/message}` ) ).
```

The sample app `z2ui5_cl_mobile_poc` in the repository's `abap/src` is the
worked example; it needs custom-controls as of 2026-12-12 or later, installed
first.

## Distribution

The shell reads its settings from the device management of your organization:
the abap2UI5 URL, a forced app lock and screenshot protection come in as
managed configuration on Android and iOS, so no user has to type an address.
A device without such management is set up by scanning a QR code with the
URL on Android; on iOS the address is typed in. The repository's
[distribution guide](https://github.com/abap2UI5-addons/embed-mobile/blob/main/docs/DISTRIBUTION.md)
has the details and the checklist for production.
