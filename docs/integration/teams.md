---
outline: [2, 4]
description: Show an abap2UI5 app in Microsoft Teams as a personal tab - why it is not an Adaptive Card, and the user exit that lets Teams frame the app. Then a wrapper page with the Teams JavaScript library, the app manifest, the upload, and the sign-in.
---
# Microsoft Teams

An abap2UI5 app can open in Microsoft Teams as a tab of its own, in the left
rail next to Chat and Calendar. You need a Teams app of your own - a manifest,
two icons and one small HTML page - and a user exit that lets Teams frame the
app.

::: info A recipe, not a shipped feature
Nothing on this page is part of the framework: it combines the
[user exit](/advanced/extensibility/user_exits) with what Microsoft documents
for Teams tabs. If something differs on your system, please open an
[issue](https://github.com/abap2UI5/docs/issues).
:::

::: tip Ready-made: embed-teams
[`abap2UI5-addons/embed-teams`](https://github.com/abap2UI5-addons/embed-teams)
is this integration as an add-on: the tab page as a BSP, a configuration page
for channel and chat tabs, the Teams theme mapped to the UI5 theme, the
sign-in in a window of Teams, a manifest generator and a demo app. It has not
been tested in a Microsoft 365 tenant yet.
:::

## What Fits Where

Of the three places Teams has for a web app, only the last can show an abap2UI5
app:

| | |
|---|---|
| A card in a chat | An **Adaptive Card** is JSON that Teams draws itself, without HTML or JavaScript, so no UI5 app runs in it. It can have a button that opens the app (`Action.OpenUrl`), which needs nothing on the ABAP side |
| The built-in Website tab | The new Teams client opens the address in the browser, not in the tab |
| A tab of your own Teams app | Teams loads the page in a frame inside the client. The rest of this page sets it up |

## How It Fits Together

```
Teams client
└── tab: wrapper page  (loads the Teams JavaScript library)
    └── frame: https://sap.example.com/sap/bc/z2ui5?app_start=Z2UI5_CL_MY_APP
```

Teams shows a tab only after the page in it has called `app.initialize( )` of
the Teams JavaScript library, which abap2UI5 does not load. The wrapper page
loads and calls it, and shows the app in a frame. Your app class does not
change.

The tab page of embed-teams and the [Excel add-in](/integration/excel) embed the
app as a UI5 component instead. abap2UI5's own node is then not framed and needs
no user exit; the headers of the tab page have to allow Teams instead.

## Step 1: Let Teams Frame the App

Every abap2UI5 response carries `X-Frame-Options: SAMEORIGIN`, so the tab stays
blank in Teams. Replace it in the method `set_config_http_get` of your user
exit with a `frame-ancestors` policy naming the hosts that may frame the app.
Only one user exit is active per system: if you have one already, add the
method's content there.

```abap
CLASS zcl_a2ui5_user_exit DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_ui5_exit.

ENDCLASS.

CLASS zcl_a2ui5_user_exit IMPLEMENTATION.

  METHOD z2ui5_if_ui5_exit~set_config_http_get.

    " SAMEORIGIN refuses every frame that Teams puts around the app
    DELETE cs_config-t_security_header WHERE n = `X-Frame-Options`.

    " frame-ancestors decides instead - as a header: browsers ignore
    " it in a <meta> policy
    APPEND VALUE #(
        n = `Content-Security-Policy`
        v = `frame-ancestors 'self'`
         && ` https://teams.microsoft.com https://*.teams.microsoft.com`
         && ` https://*.cloud.microsoft`
         && ` https://*.microsoft365.com https://*.office.com` )
        TO cs_config-t_security_header.

  ENDMETHOD.

  METHOD z2ui5_if_ui5_exit~set_config_http_post.

  ENDMETHOD.

ENDCLASS.
```

- The hosts are the ones Microsoft lists for Teams and the other Microsoft 365
  apps that can show a tab.
- `'self'` covers a wrapper page on the same SAP system. If the page is on
  another host, add that origin: a browser checks every frame around the app,
  not only the outermost.
- The header only adds `frame-ancestors`. The rest of the policy abap2UI5 sends
  stays as it is.

## Step 2: The Wrapper Page

Write one static HTML page per app. Serve it over HTTPS, not with a self-signed
certificate, and without `X-Frame-Options: DENY` or `SAMEORIGIN`, because Teams
frames this page too.

```html
<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <title>Orders</title>
  <script src="https://cdn.jsdelivr.net/npm/@microsoft/teams-js@2.57.0/dist/umd/MicrosoftTeams.min.js"></script>
  <style>
    html, body { margin: 0; height: 100%; }
    iframe { display: block; width: 100%; height: 100%; border: 0; }
  </style>
</head>
<body>
  <iframe id="app" title="Orders"></iframe>
  <script>
    // Teams shows the tab once the page has called app.initialize( )
    microsoftTeams.app.initialize().then(function () {
      document.getElementById("app").src =
        "https://sap.example.com/sap/bc/z2ui5?app_start=Z2UI5_CL_MY_APP";
    });
  </script>
</body>
</html>
```

The Teams JavaScript library is the npm package `@microsoft/teams-js`. Take it
from a CDN as above, from Microsoft's own CDN, or serve the file next to the
page. The page can be on any host; on the SAP system itself, for example as a
BSP application, `'self'` in the frame policy covers it.

## Step 3: The App Manifest

A Teams app is a zip file with three files in it: `manifest.json`, a color
icon of 192 × 192 pixels and an outline icon of 32 × 32 pixels (white on a
transparent background). The manifest of a personal tab:

```json
{
  "$schema": "https://developer.microsoft.com/json-schemas/teams/v1.17/MicrosoftTeams.schema.json",
  "manifestVersion": "1.17",
  "version": "1.0.0",
  "id": "8b2f5a3e-1c4d-4e8a-9f6b-2d7c0e1a5b93",
  "developer": {
    "name": "Contoso IT",
    "websiteUrl": "https://sap.example.com",
    "privacyUrl": "https://sap.example.com/privacy",
    "termsOfUseUrl": "https://sap.example.com/terms"
  },
  "name": {
    "short": "Orders",
    "full": "Orders from SAP"
  },
  "description": {
    "short": "The open orders of the SAP system",
    "full": "Shows the abap2UI5 app Z2UI5_CL_MY_APP of the SAP system in a Teams tab."
  },
  "icons": {
    "color": "color.png",
    "outline": "outline.png"
  },
  "accentColor": "#0A6ED1",
  "staticTabs": [
    {
      "entityId": "orders",
      "name": "Orders",
      "contentUrl": "https://sap.example.com/teams/orders.html",
      "websiteUrl": "https://sap.example.com/sap/bc/z2ui5?app_start=Z2UI5_CL_MY_APP",
      "scopes": ["personal"]
    }
  ],
  "validDomains": ["sap.example.com"]
}
```

| Field | |
|---|---|
| `id` | A GUID of your own, generated once and kept for every later version of the app |
| `version` | Raise it with every upload, or Teams keeps the previous package |
| `contentUrl` | The wrapper page from step 2 |
| `websiteUrl` | Where **Open in browser** in the tab's menu goes: the app itself, without the wrapper |
| `validDomains` | Every host the tab loads a page from - the wrapper's and the SAP system's, without `https://` |

Version 1.17 of the schema or a newer one works. One manifest can have several
entries under `staticTabs`, one per app.

## Step 4: Upload the App

Zip the three files - the files themselves, not a folder around them - and
upload the zip:

- **For yourself, to try it:** in Teams, **Apps** › **Manage your apps** ›
  **Upload an app** › **Upload a custom app**. Your tenant has to allow custom
  apps for this; many do not.
- **For your organization:** the Teams admin center, **Teams apps** ›
  **Manage apps** › **Upload new app**, and a setup policy that pins the app
  for the users who need it.

The app then appears under **Apps**, and **Pin** puts it in the left rail.

## Sign-In

The tab shows whatever the SAP system answers, including its sign-in:

- **A logon that redirects fails in the frame.** A SAML logon sends the frame to
  the identity provider, which refuses to be framed: Microsoft Entra ID answers
  with `X-Frame-Options: DENY`, and the tab stays blank. For basic
  authentication, the client decides whether it shows a prompt inside a frame.
- **The way around it is a window.** `authentication.authenticate( )` of the
  Teams JavaScript library opens a page in a top-level window of Teams, where
  SAML, Kerberos or a password logon work. embed-teams does this: its tab page
  shows **Sign in** when the abap2UI5 service has no session. The tab page and
  the logon page then need different logon settings in SICF; its README has
  them.
- **The session cookie has to be allowed in a frame.** In the tab the SAP
  session cookie is a third-party cookie, whatever host the wrapper page is on.
  A browser sends it only with `SameSite=None; Secure`. How the ABAP side sets
  that depends on the kernel: see SAP Notes 2893546 and 2887651. With a sign-in
  window the cookie must not be `Partitioned`, or the frame does not get it. A
  browser that blocks third-party cookies altogether loses the session.

The cookie rules are those of the client: Edge webview for the Teams desktop
client on Windows, your browser for the web client.

## Troubleshooting

| What you see | Why |
|---|---|
| The tab stays white, the browser console says `Refused to display ... in a frame` | The exit from step 1 is not active, or the console names a host that is missing from `frame-ancestors` |
| A spinner, then "There was a problem reaching this app" | The wrapper page did not call `app.initialize( )`, or could not load the Teams JavaScript library |
| The tab turns blank at the logon | The identity provider refuses to be framed - see [Sign-In](#sign-in) |
| A login form in a loop, or a timeout after the first click | The session cookie does not survive the frame - see [Sign-In](#sign-in) |

To read the console messages, open the tab in the web client
(`teams.microsoft.com`) with the browser's developer tools.
