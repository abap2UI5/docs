---
outline: [2, 4]
description: abap2UI5 apps in the task pane of Microsoft Excel with the Excel Add-in - a host page on your SAP system, the add-in manifest, the deployment and Excel on the web. And the ExcelBridge control that lets the app read and write the workbook.
---
# Excel Add-in

Run an abap2UI5 app in the task pane of Excel, the panel on the right of the
workbook, to write an ABAP table into a sheet or take the selected cells back
into the app. Two add-ons do that:

- [`abap2UI5-addons/embed-excel`](https://github.com/abap2UI5-addons/embed-excel),
  the Excel Add-in: a host page you pull into your system with abapGit, and a
  manifest that tells Excel where it is
- [custom-controls](https://github.com/abap2UI5-addons/custom-controls) with the
  custom control `z2ui5_cci.cc.ExcelBridge`, which reads and writes the workbook

::: info Preview — proof of concept
The add-in is checked by CI against a stand-in for Office.js, and nobody has
run it in a real Excel yet. The core's own `z2ui5.cc.ExcelBridge` was
removed after 1.153.0 ([Deprecations](/resources/deprecations#bridge-controls)).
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

Office.js only works in the top page of the task pane, and abap2UI5's own page
neither loads foreign scripts nor can be framed. So the host page loads
Office.js and embeds the app with the [embed control](/advanced/fiori). The app
then runs in the same window as Office.js, where `ExcelBridge` can reach the
workbook.

The host page and the abap2UI5 service must share one origin, because abap2UI5
refuses a roundtrip from another one. So the page is a BSP of the same system -
or, without BSPs, served by an approuter or a reverse proxy that puts both under
one host.

## Requirements

- **abap2UI5 1.152.0 or later**, and the tag `1.153.0` or later of
  **[custom-controls](https://github.com/abap2UI5-addons/custom-controls)** for
  `ExcelBridge` (`1.153.0-702` on NetWeaver 7.02 to 7.40).
- **UI5 1.71 or later** on the system. The host page asks for the theme
  `sap_horizon`, which needs UI5 1.102; below that, write the manifest with
  `--theme sap_fiori_3`.
- **HTTPS** with a certificate the users' machines trust - Office loads
  add-ins over HTTPS only.
- **Excel**: Microsoft 365, or Excel 2019 or later on Windows or Mac; a
  volume-licensed Excel 2016 is too old. For Excel on the web, see
  [below](#excel-on-the-web).
- **Node.js 22** on your own machine, to write the manifest.

## Install

1. **Pull [custom-controls](https://github.com/abap2UI5-addons/custom-controls)
   with abapGit**. Without it, the view of the demo app does not load.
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
   shows the demo with a line saying it does not run in Excel.
5. Write [the manifest](#the-manifest) and [deploy it](#deploy).

On ABAP Cloud there are no BSP applications: pull custom-controls and only
the demo app (`src/01`), and serve the host page from an approuter, as the
repository's `examples/approuter` shows.

## The Manifest

The manifest tells Excel about the add-in. Write it for your system and your
app in a clone of the repository:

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

Write one manifest per app: each is an add-in of its own, with its own button
on the Home tab. The repository's README lists every option.

## Deploy

- **For your organization:** the Microsoft 365 admin center, **Settings** ›
  **Integrated apps** › **Upload custom apps**, app type *Office Add-in*,
  then the users or groups who get it. The add-in appears in their Excel, which
  can take a few hours.
- **For yourself, to try it:** in Excel on the web, open a workbook, then
  **Home** › **Add-ins** › **More Settings** › **Upload My Add-in**. For Excel
  on Windows and on the Mac, see the README.

The **abap2UI5** button on the Home tab then opens the task pane. The ICF node
decides the logon. On the desktop the task pane is a top-level window, so single
sign-on works as in a browser. Name an identity provider on another host in the
manifest (`--app-domain`), or the desktop opens its logon page in the system
browser instead of the task pane.

## Excel on the Web

Excel on the web works on a best-effort basis. It shows the task pane in a frame
inside an Office page, so three things matter that do not on the desktop:

- **Framing.** The host page's responses - not those of abap2UI5's own node -
  have to allow the Office hosts as frame ancestors and must not carry
  `X-Frame-Options: SAMEORIGIN`. The README has the hosts and an ICM rewrite
  rule that sets the header. Microsoft publishes no fixed list of the hosts, so
  check the frame chain in your tenant with the browser's developer tools.
- **Cookies.** In a frame, the SAP session cookies are third-party cookies:
  they need `SameSite=None; Secure`, and a browser that blocks third-party
  cookies, as Safari does, loses the session.
- **Logon.** An identity provider that refuses to be framed fails in the task
  pane. So without a session the host page shows **Sign in** and opens the
  logon in a dialog of Office, a top-level window where SAML, Kerberos or a
  password logon work. The host page and the logon page then need different
  logon settings in SICF; the README has them.

## Apps That Use the Workbook

Any abap2UI5 app runs in the task pane. To reach the workbook, declare the
namespace ``a( n = `xmlns:cci` v = `z2ui5_cci.cc` )`` and add an `ExcelBridge`,
which renders nothing. Here a button calls its `write` without a roundtrip:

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
| `rows` | The ABAP table to write |
| `columns` | The fields to write, in their order: a comma-separated list of field names, or a bound table of rows with `KEY`, `HEADER` and `NUMBER_FORMAT`. Empty: every field of the first row |
| `target` | Where to write: a cell address such as `B3` (default `A1`), `selection`, or `newSheet` |
| `sheetName` | The sheet of the cell address (empty: the active one), or the name of the new sheet |
| `asTable` | An Excel table (the default) rather than a plain range |
| `header` | With `asTable` off: write the column headers as the first row (the default). An Excel table always has them |
| `numberFormats` | The Excel number format of each column whose `NUMBER_FORMAT` is empty: a bound table along the columns, or a structure keyed by column. Default: `General` for a number, `yyyy-mm-dd` for a date (with a time, `yyyy-mm-dd hh:mm:ss`), text (`@`) for a string |
| `maxCells` | The most cells one write or read may carry, header included; default 20,000, at most 100,000. More is refused with `OnError` and nothing is written or read |
| `selection`, `selectionAddress` | What a read puts back: the selected cells as rows `COL1`, `COL2`, … and their address |
| `readText` | Read the cells as the text Excel displays, such as `15.01.2024`, instead of their values, such as the ISO date; default `false` |
| `selectionChange` | Fire `OnSelectionChange` whenever the user selects something else; default `false` |
| `available` | Turns true once Excel answered - bind a button's `visible` to it |

In an event handler, the same call runs after the roundtrip, here to read the
selected cells:

```abap
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `excel` ) ( `read` ) ) ).
```

The control answers with these events:

- `OnWritten` and `OnRead`, each carrying the `address` of the range and its
  `rowCount` and `columnCount`
- `OnError` with a `message` and a `code`: `NotAvailable` outside Excel,
  `TooLarge`, `NoData`, `InvalidTarget`, or a code of Excel itself
- `OnSelectionChange` with the `address` the user selected. It fires 300 ms
  after the last change, so a drag across the sheet is one event.

Values keep their types. A string is written as text, so a material number keeps
its leading zeros and nothing becomes a formula. Numbers stay numbers, and ABAP
dates become Excel dates.

For a complete app, see `Z2UI5_CL_XL_DEMO` in the repository: a material list
with *Export to Excel*, *Take selection* and a *Follow selection* switch.

## Word, PowerPoint, Outlook

The add-in and `ExcelBridge` work with Excel only. The same approach would show
an app in the task pane of Word, PowerPoint or Outlook, without access to the
document, but no add-in for them exists yet.
