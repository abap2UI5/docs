---
outline: [2, 4]
description: Run abap2UI5 apps in SAP Build Work Zone and other BTP services through the connector app, with an on-premise or cloud ABAP backend.
---
# Build Work Zone

Show your abap2UI5 apps as tiles in SAP Build Work Zone, with an on-premise or a cloud ABAP backend. It takes three parts:

1. **Destination** — a BTP destination points to the HTTP service of the ABAP system that runs your abap2UI5 apps.
2. **Connector app** — a small UI5 app deployed to BTP. It renders the abap2UI5 frontend and sends every request through the destination to your ABAP backend. It is one view with the [embed control](https://github.com/abap2UI5-addons/embed-ui5-control) (`@abap2ui5/embed-control` on npm); the framework's own minimal app, [`app_source/`](https://github.com/abap2UI5/abap2UI5/tree/main/app_source), is the template. If its `npm install` finds no matching version of the control, see the note on [S/4 Public Cloud](/configuration/s4_public_cloud#_4-deploy-the-ui5-app-optional) and use the folder `app_source` in place of `app`.
3. **Work Zone content** — the connector app is added to the site and assigned to a role. The parameter `app_start` of a tile names the app class, so one deployed connector serves any number of tiles.

## Configuration

### Destination

Create this destination in your BTP subaccount (**Connectivity → Destinations**):

- Name: `BACKEND_ABAP2UI5`
- Type: `HTTP`
- Description: abap2UI5 Destination
- URL: `https://<your-abap-system>/sap/bc/z2ui5`, on ABAP Cloud `https://<your-abap-system>/sap/bc/http/sap/z2ui5`
- Proxy Type: Internet
- Authentication: `BasicAuthentication`
- User: *(user)*
- Password: *(password)*

Change it where your landscape needs it:

- On-premise system not reachable from the internet: Proxy Type `OnPremise` with the SAP Cloud Connector.
- Production: principal propagation or `SAMLAssertion` instead of basic authentication. With `BasicAuthentication` every user works as the one user of the destination.

### Extra Properties

Add these properties to the destination:

| Property | Value | Description |
|---|---|---|
| HTML5.DynamicDestination | `true` | Lets HTML5 apps resolve this destination at runtime |
| product.name | `ABAP System` | Names the backend type for the Work Zone tile configuration |
| sap-client | *(your client number)* | The SAP system client to connect to (e.g., `001`) |
| WebIDEEnabled | `true` | Enables the destination for SAP Business Application Studio |
| WebIDEUsage | `odata_abap,dev_abap` | Declares supported protocols for development tools |

### Work Zone Setup

1. Subscribe to **SAP Build Work Zone** (standard edition is sufficient) in your subaccount and open the **Site Manager**.
2. In the connector app's `manifest.json`, set `sap.app/dataSources/http/uri` to the path that is routed to the destination. It has to be a path on the page's own origin; the control refuses another host. Then deploy the app to your subaccount's HTML5 application repository.
3. In the **Content Manager**, add the deployed app, assign it to a group and to the `Everyone` role (or your own role), and add it to a site page.
4. Create one tile per app class and name the class in its parameter `app_start`.

The tile then opens the app inside the Work Zone shell. The same content also appears in [SAP Mobile Start](/configuration/mobile_start).

### As a Card

Instead of a tile, an app can sit on a Work Zone page as a UI Integration Card. The [embed control's repository](https://github.com/abap2UI5-addons/embed-ui5-control/tree/standard/card) ships one on its branch `standard`: the app class is a card parameter, the backend a card destination. It needs abap2UI5 1.146.0 or later; its README has the steps.

### The Origin Check

abap2UI5 refuses a POST whose `Origin` names another host than its own (403, `CSRF validation failed`). Behind Work Zone the browser's `Origin` is Work Zone's. abap2UI5 accepts it by default when the proxy passes Work Zone's host in `X-Forwarded-Host` (`check_trust_forwarded_host`). Where the proxy does not, the only switch left is `check_csrf_active = abap_false` in `set_config_http_post` of the [user exit](/advanced/extensibility/user_exits). It turns the check off for the whole endpoint: see [Security](/configuration/security#cross-site-request-forgery-csrf).

### Custom Controls

The destination reaches one path of the backend, the one in its URL. A control works in Work Zone only when that endpoint serves it ([Custom Controls](/advanced/extensibility/custom_control)):

- **[custom-controls](https://github.com/abap2UI5-addons/custom-controls) add-on: works.** The endpoint serves its controls. That needs abap2UI5 1.152.0 or later and the tag `1.153.0` of the add-on or later, which has no BSP `Z2UI5_CCI`.
- **Controls in a BSP of their own: do not load.** An example is `Z2UI5_CCC` from [customer-frontend-extension](https://github.com/abap2UI5-addons/customer-frontend-extension).

## Background
The article series behind this page has a screenshot of every dialog:
- [Installation & Configuration of BTP](https://www.linkedin.com/pulse/abap2ui5-integration-sap-business-technology-platform-13-installation-lf1re/)
- [Setup SAP Build Work Zone](https://www.linkedin.com/pulse/abap2ui5-integration-sap-business-technology-platform-23-setup-ujdqe/)

SAP's own tutorials cover the generic Work Zone plumbing: [Configure SAP Build Work Zone](https://developers.sap.com/tutorials/spa-configure-workzone.html) and [Integrate Your Application with SAP Build Work Zone](https://developers.sap.com/tutorials/integrate-with-work-zone.html).
