---
outline: [2, 4]
description: Every place an abap2UI5 app can appear outside its own browser tab - Fiori Launchpad, SAP Build Work Zone, SAP Mobile Start and a native mobile shell. Also other UI5 apps and web pages, Microsoft Teams, Microsoft Excel, another ABAP system and AI agents.
---
# Integration

An abap2UI5 app is one URL on your ABAP system, and most places that can show
a web page can show it. Find your place in the table and open its page.

## Where an App Can Appear

| Where | How | Page |
|---|---|---|
| Fiori Launchpad on S/4HANA on-premise or private cloud | A tile with a target mapping on the `z2ui5` app | [Fiori Launchpad](/configuration/launchpad) |
| SAP Build Work Zone | A connector app on BTP, forwarding through a destination | [Build Work Zone](/configuration/btp) |
| A Fiori elements object page, your own UI5 app, a UI Integration Card | The `z2ui5.embed.Container` control from npm | [Fiori Elements Integration](/advanced/fiori) |
| Any web page - React, Vue, Angular or plain HTML | The custom element `<abap2ui5-app>` of an alternative frontend built on UI5 Web Components, for the controls of the portable view profile | [`embed-webcomponent`](https://github.com/abap2UI5-addons/embed-webcomponent) |
| SAP Mobile Start on iOS and Android | The tiles of your Work Zone site, mirrored | [Mobile Start](/configuration/mobile_start) |
| A native app on iOS and Android | A generic shell around a webview, with a bridge to the scanner | [Native Mobile Shell](/integration/mobile_shell) |
| Microsoft Teams | A personal tab of a Teams app of your own | [Microsoft Teams](/integration/teams) |
| Microsoft Excel | A task pane add-in; the app can read and write the workbook | [Excel Add-in](/integration/excel) |
| Another ABAP system | A connector that forwards every roundtrip | [RFC Connector](/advanced/rfc), [HTTP Connector](/advanced/http) |
| An AI agent | The app's screen as data, over MCP | [Agent-Operable Apps](/advanced/agents) |
| SAP Joule | A skill that opens the app with a link, or an action on a service of the same system | [SAP Joule](/integration/joule) |

## Component or Frame

An app inside something else runs in one of two ways, which decides what you
set up on the ABAP side.

**The app runs as a UI5 component.** The Fiori Launchpad, SAP Build Work
Zone, the embed control and the Excel add-in load the abap2UI5 frontend into
a page of their own. Nobody frames abap2UI5's own node, and its HTTP handler
stays as it is.

**The app runs in a frame.** A Microsoft Teams tab shows a web page in a frame,
on another origin than Teams. By default a browser refuses that for abap2UI5:
every response carries `X-Frame-Options: SAMEORIGIN`, the protection against
clickjacking. A [user exit](/advanced/extensibility/user_exits) names the
hosts that may frame the app; the
[Teams page](/integration/teams#step-1-let-teams-frame-the-app) shows it.

Excel on the web combines the two: Office frames the add-in's page, which
loads the app as a component. So the frame policy goes on the add-in's page,
and abap2UI5's node keeps its default. The add-on
[`embed-teams`](https://github.com/abap2UI5-addons/embed-teams) does the same
for a Teams tab.

A frame also affects the sign-in: the SAP session cookie becomes a third-party
cookie, which browsers restrict - see
[Microsoft Teams](/integration/teams#sign-in) and
[Excel Add-in](/integration/excel#excel-on-the-web).
