---
outline: [2, 4]
description: Build a UI5 custom control and use it in abap2UI5 apps - the resource roots z2ui5_ccc and z2ui5_cci, where each is served from, and the view code on the ABAP side.
---
# Custom Controls

A custom control is a UI5 control like any other: a JavaScript module in a BSP
of your own, used in an abap2UI5 view through its XML namespace.

## Frontend

The abap2UI5 frontend reserves two resource roots, so a control needs no change
to the framework's `index.html` or `manifest.json`, which the next update would
overwrite:

| Root | Served from | For |
|---|---|---|
| `z2ui5_ccc` | the BSP `Z2UI5_CCC` | your own controls, icon fonts and CSS — start from the [customer-frontend-extension](https://github.com/abap2UI5-addons/customer-frontend-extension) template |
| `z2ui5_cci` | the abap2UI5 endpoint itself, out of ABAP classes | the community controls of the [custom-controls](https://github.com/abap2UI5-addons/custom-controls) add-on, where a control that is useful to others belongs |

To build a control of your own (Standard ABAP only: ABAP Cloud cannot import a
BSP):

1. Fork the template. `app/webapp/cc/Example.js` defines the control
   `z2ui5_ccc.cc.Example` with a property a view can bind, an event and a
   renderer: copy it and adapt it. A source line has 255 characters at most, and
   a folder under `app/webapp` contains no further folder.
2. Run `npm ci` once and `npm run app2bsp` after every change. It turns
   `app/webapp` into the BSP files under `src/01`; commit both.
3. Pull the fork with abapGit, and check in `SICF` that
   `/sap/bc/ui5_ui5/sap/z2ui5_ccc` is active.
4. Open `?app_start=z2ui5_cl_ccc_sample_00`, the check app of the template: when
   its badge shows and reacts to a click, the BSP is served.

The browser loads the control from `/sap/bc/ui5_ui5/sap/z2ui5_ccc/cc/Example.js`
the first time a view uses it. That is your own system, so the default
Content-Security-Policy already allows it.

A stylesheet or an icon font is not loaded by its name in a view. Register it in
`app/webapp/cc/Extension.js`, and call `z2ui5_cl_ccc=>render( page )`, a class
of the template, in every view that uses it, before the controls that need it.

The custom-controls add-on ships no BSP. From 1.152.0 on, the abap2UI5 endpoint
serves its controls and their third-party libraries out of ABAP classes, from
the same address as the app. That needs no ICF node, no internet access in the
browser and no Content-Security-Policy entry, and it works on ABAP Cloud and
behind one destination in [SAP Build Work Zone](/configuration/btp).

## Backend

A custom control needs no wrapper class: the view builder writes whatever
element and namespace you pass. Declare the namespace on the view and write the
element and its properties; `mv_value` is a public attribute of the app:

```abap
view->ele( n = `View` ns = `mvc`
    )->a( n = `xmlns`           v = `sap.m`
    )->a( n = `xmlns:mvc`       v = `sap.ui.core.mvc`
    )->a( n = `xmlns:z2ui5_ccc` v = `z2ui5_ccc.cc`

    )->ele( `Page`
        )->tag( n = `Example` ns = `z2ui5_ccc`
            )->a( n = `text`  v = client->_bind( mv_value )
            )->a( n = `press` v = client->_event( `MY_EVENT` ) ).
```

When the control does not render, open
`/sap/bc/ui5_ui5/sap/z2ui5_ccc/cc/Example.js` in the browser. An error page
means that the BSP is not installed or its node is not active. When the
JavaScript appears, compare the view's `xmlns:` with the namespace in the
module: the two roots differ in their last letter only.

To change the abap2UI5 frontend itself, for a pull request to the framework,
see [Frontend](/advanced/extensibility/frontend).
