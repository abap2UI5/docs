---
outline: [2, 4]
description: abap2UI5 apps in the task pane of Microsoft Excel with the Excel Add-in - a host page on your SAP system, the add-in manifest, the deployment and Excel on the web. And the ExcelBridge control that lets the app read and write the workbook.
---
# Excel Add-in

An abap2UI5 app can run in the task pane of Excel, the panel on the right of
the workbook, and read and write that workbook. The app stays an ABAP class:
it puts an ABAP table into a sheet, or takes the selected cells back into
the app, with the custom control `ExcelBridge` of
[custom-controls](https://github.com/abap2UI5-addons/custom-controls)
(`z2ui5_cci.cc.ExcelBridge`).
The Excel Add-in around it is [`abap2UI5-addons/embed-excel`](https://github.com/abap2UI5-addons/embed-excel):
a host page you pull into your system with abapGit, and a manifest that tells
Excel where it is.

::: info Preview — proof of concept
The add-in is checked by CI against a stand-in for Office.js, and nobody has
run it in a real Excel yet. The control comes with
[custom-controls](https://github.com/abap2UI5-addons/custom-controls),
installed next to abap2UI5; the core's own `z2ui5.cc.ExcelBridge` was removed
after 1.153.0 ([Deprecations](/resources/deprecations#bridge-controls)).
:::

## How It Works

```
Excel ── task pane
          │  https://<sap-host>/sap/bc/ui5_ui5/sap/z2ui5_xl/index.html?app=Z2UI5_CL_XL_DEMO
          ▼
        host page (BSP Z2UI5_XL)
          ├─ Office.js              from Microsoft's CDN
          ├─ UI5                    the system's own
          └─ z2ui5.embed.Container  the abap2UI5 app, embedded
                │  GET  /sap/bc/z2ui5?z2ui5-bundle       the abap2UI5 frontend
                │  GET  /sap/bc/z2ui5?z2ui5-bundle=cci   the custom controls
                │  POST /sap/bc/z2ui5                    the roundtrips
                ▼
              your app ── z2ui5_cci.cc.ExcelBridge ── the workbook
```

Office.js only works in the top page of the task pane, and abap2UI5's own
page neither loads foreign scripts nor lets itself be framed. So the add-in
brings a page of its own: it loads Office.js and embeds the abap2UI5 app with
the [embed control](/advanced/fiori), the same one a Fiori elements page
uses. The app then runs in the same window as Office.js, which is what lets
`ExcelBridge` reach the workbook.

The host page and the abap2UI5 service share one origin, because abap2UI5
refuses a request from another one. That is why the page is a BSP of the same
system - or, where there are no BSPs, served by an approuter or a reverse
proxy that puts both under one host.

## Requirements

- **abap2UI5 1.152.0 or later**, and
  **[custom-controls](https://github.com/abap2UI5-addons/custom-controls)**
  as of 2026-12-12 or later for `ExcelBridge`.
- **UI5 1.71 or later** on the system. The host page asks for the theme
  `sap_horizon`, which needs UI5 1.102; below that, write the manifest with
  `--theme sap_fiori_3`.
- **HTTPS** with a certificate the users' machines trust - Office loads
  add-ins over HTTPS only.
- **Excel**: Microsoft 365, or Excel 2019 or later on Windows or Mac. Excel
  on the web works on a best-effort basis, [below](#excel-on-the-web). A
  volume-licensed Excel 2016 is too old for the manifest.
- **Node.js 22** on your own machine, to write the manifest.

## Install

1. **Pull [custom-controls](https://github.com/abap2UI5-addons/custom-controls)
   with abapGit** if the system does not have it yet. Without it, the view of
   the demo app does not load.
2. **Pull
   [`abap2UI5-addons/embed-excel`](https://github.com/abap2UI5-addons/embed-excel)
   with abapGit** into a package of its own, on the system that runs abap2UI5 -
   on NetWeaver 7.02 to 7.40 from the branch `702`. It brings the demo app
   `Z2UI5_CL_XL_DEMO`, the BSP application `Z2UI5_XL` with the host page, and
   its ICF nodes.
3. **In SICF**, check that `/sap/bc/ui5_ui5/sap/z2ui5_xl` is active, with the
   same logon settings as `/sap/bc/z2ui5`.
4. **Try it in a browser** first:
   `https://<sap-host>/sap/bc/ui5_ui5/sap/z2ui5_xl/index.html?app=Z2UI5_CL_XL_DEMO`
   shows the demo with a line saying it does not run in Excel. The page works
   outside Office as a plain embedding.

On ABAP Cloud there are no BSP applications: pull custom-controls and only
the demo app (`src/01`), and serve the host page from an approuter, as the
repository's `examples/approuter` shows.

## The Manifest

Excel learns about an add-in from its manifest. A clone of the repository
writes it for your system and your app:

```bash
npm ci
npm run manifest -- --host https://my.sap.example \
  --app Z2UI5_CL_MY_APP --client 100 --out manifest.xml
```

| Option | |
|---|---|
| `--host` | The system as the users' browsers reach it - HTTPS, origin only |
| `--app` | The abap2UI5 app the task pane starts |
| `--client`, `--language` | `sap-client` and `sap-language` for the page |
| `--param name=value` | A startup parameter, read in the app with `client->get( )-t_comp_params`; repeatable |
| `--app-domain` | Another origin the task pane may navigate to, such as your identity provider; repeatable |
| `--version` | Raise it with every change to a manifest that is already deployed |

One manifest is one app: each gives an add-in of its own, with its own
button on the Home tab. The repository's README lists every option.

## Deploy

- **For your organization:** the Microsoft 365 admin center, **Settings** ›
  **Integrated apps** › **Upload custom apps**, app type *Office Add-in*,
  then the users or groups who get it. The add-in appears in their Excel
  without any setup on their machines; it can take a few hours.
- **For yourself, to try it:** in Excel on the web, open a workbook, then
  **Home** › **Add-ins** › **More Settings** › **Upload My Add-in**. Excel on
  Windows and on the Mac load it from a shared folder or a local folder; the
  README has both.

Once installed, the **abap2UI5** button on the Home tab opens the task pane.
The logon is whatever the ICF node asks for: on the desktop the task pane is
a top-level window, so single sign-on works as it does in a browser. An
identity provider on another host has to be in the manifest (`--app-domain`);
otherwise the desktop opens its logon page in the system browser instead of
the task pane.

## Excel on the Web

Excel on the web shows the task pane in a frame inside an Office page. Three
things matter there that do not on the desktop:

- **Framing.** The host page's responses - not abap2UI5's own node - have to
  allow the Office hosts as frame ancestors and must not carry
  `X-Frame-Options: SAMEORIGIN`. Microsoft publishes no fixed list of the
  hosts around the task pane; the README gives the set known to host Excel
  on the web and how to set the header with an ICM rewrite rule. Check the
  frame chain in your tenant with the browser's developer tools.
- **Cookies.** In a frame, the SAP session cookies are third-party cookies:
  they need `SameSite=None; Secure`, and a browser that blocks third-party
  cookies, as Safari does, loses the session.
- **Logon.** An identity provider that refuses to be framed fails in the task
  pane. So without a session the host page shows **Sign in** and opens the
  logon in a dialog of Office - a top-level window, where SAML, Kerberos or a
  password logon work as in a browser. The host page and the logon page then
  need different logon settings in SICF; the README has them.

## Apps That Use the Workbook

Any abap2UI5 app runs in the task pane. To talk to the workbook, the view
declares the namespace, ``a( n = `xmlns:cci` v = `z2ui5_cci.cc` )``, and
carries an `ExcelBridge`, which renders nothing. A button calls its `write`
without a roundtrip:

```abap
page->tag( n = `ExcelBridge` ns = `cci`
    )->a( n = `id`      v = `excel`
    )->a( n = `rows`    v = client->_bind( materials )
    )->a( n = `columns` v = `MATNR,MAKTX`
    )->a( n = `target`  v = `newSheet`
    )->a( n = `OnError` v = client->_event( val = `XL_ERROR` arg = `${$parameters>/message}` ) ).

page->tag( `Button`
    )->a( n = `text`  v = `Export to Excel`
    )->a( n = `press` v = client->follow_up_action( val   = client->cs_event-control_by_id
                                                    t_arg = VALUE #( ( `excel` ) ( `write` ) ) ) ).
```

| Property | |
|---|---|
| `rows`, `columns` | The ABAP table to write, and which of its fields go into the sheet, in which order, under which header: a comma-separated list of field names, or a bound table of rows with `KEY`, `HEADER` and `NUMBER_FORMAT`. Empty, every field of the first row goes in |
| `target` | Where: a cell address such as `B3` (the default is `A1`), `selection`, or `newSheet` |
| `sheetName` | The sheet a cell address is on (empty: the active one), or the name of the new sheet |
| `asTable` | An Excel table (the default) rather than a plain range |
| `header` | With `asTable` off: write the column headers as the first row (the default). An Excel table always has them |
| `numberFormats` | The Excel number format per column - a bound table along the columns, or a structure keyed by column - for a column whose `NUMBER_FORMAT` is empty; without one a number is `General`, a date `yyyy-mm-dd` (with a time, `yyyy-mm-dd hh:mm:ss`) and a string text (`@`) |
| `maxCells` | The most cells one write or read may carry, header included; default 20,000, at most 100,000. More is refused with `OnError` and nothing is written or read |
| `selection`, `selectionAddress` | What a read puts back: the selected cells as rows `COL1`, `COL2`, … and their address |
| `readText` | Read the cells as the text Excel displays instead of their values - a formatted date as `15.01.2024` rather than as the ISO date it stands for; default `false` |
| `selectionChange` | Fire `OnSelectionChange` with the new address whenever the user selects something else; off by default |
| `available` | Turns true once Excel answered - bind a button's `visible` to it |

In an event handler, the same call as a statement runs after the roundtrip,
here to read the selected cells:

```abap
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `excel` ) ( `read` ) ) ).
```

The control answers with these events:

- `OnWritten` and `OnRead`, each carrying the `address` of the range and its
  `rowCount` and `columnCount`
- `OnError` with a `message` and a `code`: `NotAvailable` outside Excel,
  `TooLarge`, `NoData`, `InvalidTarget`, or a code of Excel itself
- `OnSelectionChange` with the `address` the user selected, when
  `selectionChange` is on. It is held back for 300 ms, so a drag across the
  sheet is one event.

Values keep their types. A string is written as text, so a material number keeps
its leading zeros and nothing becomes a formula. Numbers stay numbers, and ABAP
dates become Excel dates. Outside Excel, in a plain browser, `write` and
`read` only fire `OnError`, so the same app runs in both places.

The demo app `Z2UI5_CL_XL_DEMO` in the repository is the worked example: a
material list with *Export to Excel*, *Take selection* and a *Follow
selection* switch.

## Word, PowerPoint, Outlook

The add-in is built for Excel, and `ExcelBridge` speaks to Excel only. The
approach - a host page with Office.js and the embed control - would carry an
abap2UI5 app into the task pane of Word, PowerPoint or Outlook as well, with
a manifest for that host and without access to the document. None of these
exists yet.
