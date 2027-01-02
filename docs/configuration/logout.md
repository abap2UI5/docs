---
outline: [2, 4]
description: Logging a user off from an abap2UI5 app with the client event system_logout - which of the launchpad, ICF and BSP sessions it ends in each startup context. Also the post-logoff URL, the SICF logoff page and what single sign-on leaves open.
---
# Logout

The client event `system_logout` logs the user off. Which sessions it ends depends on how the app was started: from a launchpad tile, the HTTP endpoint or the BSP. The sample [`Z2UI5_CL_SMP_APP_361`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_361.clas.abap) in abap2UI5/samples is a working example.

## The Logout Event
Fire it in an event handler, for example after saving:
```abap
client->follow_up_action( client->cs_event-system_logout ).
```

To log off without a roundtrip to the backend, pass the same call to the button instead: `` )->a( n = `press` v = client->follow_up_action( client->cs_event-system_logout ) ``.

Optionally pass a same-origin URL as the first argument. The browser then navigates there instead of to `/sap/public/bc/icf/logoff`, so the URL has to end the session itself - see [Custom Post-Logoff URL](#custom-post-logoff-url):
```abap
client->follow_up_action(
  val   = client->cs_event-system_logout
  t_arg = VALUE #( ( `/sap/public/bsp/sap/system/logoff.htm` ) ) ).
```

## How It Works

### Startup Contexts
| Context | Typical URL | Fiori Launchpad shell? |
|---|---|---|
| Fiori Launchpad tile | `…/sap/bc/ui2/flp#Z2UI5-display` | yes |
| ICF HTTP handler (`Z2UI5_CL_UI5_ICF_HANDLER`, or a class of yours) | `…/sap/bc/z2ui5` or `…/sap/bc/<your-service>` | no |
| BSP application (`Z2UI5` — part of the abap2UI5 package `src/03`, the app the launchpad starts) | `…/sap/bc/bsp/sap/z2ui5/index.html` | no |

### Session Layers
Up to three sessions can exist at once. Ending one does not end the others:

- **Fiori Launchpad shell** — the launchpad UI in the browser, `sap.ushell.Container`. Exists only if the app was opened from a tile.
- **ICF / SSO session** — the authenticated AS ABAP session. Cookies `MYSAPSSO2` and `SAP_SESSIONID_*`. Ended by `/sap/public/bc/icf/logoff`.
- **BSP stateful context** — the server-side state a BSP application keeps by default. Cookie `sap-contextid`, scoped to `/sap/bc/bsp/sap/<app>/`. Visible in `SM04` as a Plugin HTTP session. Ended by `?sap-sessioncmd=logoff` on a URL inside the BSP application.

### What `system_logout` Does
| Started from | Launchpad shell | ICF / SSO | BSP context |
|---|---|---|---|
| Fiori Launchpad tile | calls `Container.logout()` | handled by the shell | — |
| ICF handler URL | — | redirect to `/sap/public/bc/icf/logoff` | — |
| BSP URL | — | redirect to `/sap/public/bc/icf/logoff` | hidden iframe to `?sap-sessioncmd=logoff` first |

## Customization

### Custom Post-Logoff URL
The URL in `t_arg` is opened *instead of* `/sap/public/bc/icf/logoff` (on a BSP URL, after the BSP context is ended) and, inside the launchpad, instead of the shell's `Container.logout()`. So only a URL that logs off itself ends the ICF / SSO session, such as the standard BSP logoff page in [The Logout Event](#the-logout-event). A plain landing page leaves the user logged on. To land somewhere else after the standard logoff, configure it in `SICF` (below).

::: warning
The URL must be same-origin. Any other URL is rejected with the error box *Invalid logout URL. Only relative URLs to the same domain are allowed.*, and the user stays logged on.
:::

### SICF Configuration
The endpoint `/sap/public/bc/icf/logoff` is part of the SAP system, not abap2UI5. What it shows or redirects to is configured in transaction `SICF` under **Service → Error Pages → Logoff Page**. Common patterns:

| Goal | SICF setting |
|---|---|
| Show SAP's "you have logged off" page | leave default |
| Redirect to the Fiori Launchpad | Redirect to URL = `…/sap/bc/ui2/flp` |
| Redirect to a custom company page | Redirect to URL = your page |
| Force a fresh login prompt | combine with disabling SSO for that path |

This is a Basis task. Check this setting first when a user logs out and comes right back into the launchpad.

### Run Inside the Fiori Launchpad
Only an app started from a tile goes through `Container.logout()` and the launchpad's own logoff flow. On a BSP or handler URL there is no shell.

## Single Sign-On
With SSO (SAML, Kerberos, X.509, OIDC, …), the logout event ends the SAP sessions, but not the session at the Identity Provider. The next request to a protected SAP URL logs the user on again without a prompt, as if the logout had failed.

To log off everywhere, one of these is needed:

- call the Identity Provider's own Single Logout (SLO) endpoint
- close the browser, which drops the session cookies of the Identity Provider; closing the tab is not enough
- build a server-side logout flow for your landscape
