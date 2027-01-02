---
outline: [2, 4]
description: Bring SAP Joule and an abap2UI5 app together - a Joule skill that opens the app with a link, or an action that calls a service of the ABAP system. What SAP Build needs, and where agent-operable apps fit in.
---
# SAP Joule

Joule is SAP's assistant: the user asks in a chat, and Joule answers or does
the work. Skills, built in Joule Studio of SAP Build, extend it. A skill can
open an abap2UI5 app, or call a service of the ABAP system the app runs on.

::: info A recipe, not a shipped feature
Nothing on this page has been tried in a Joule tenant. It follows SAP's
documentation of Joule Studio as of November 2026; check the current SAP Build
documentation before you build on it, and an
[issue](https://github.com/abap2UI5/docs/issues) helps the next reader.
:::

## What a Skill Can Reach

A Joule skill does not call a system directly. It calls an **action** of SAP
Build, made from an API behind a destination on SAP BTP: an OData service, or
a REST API with a description of its operations. The skill passes values to
the action and reads what it returns.

An abap2UI5 app is no such API: it is a user interface behind a URL, and its
roundtrips carry the screen, not a business object. That leaves the two ways
below.

## Open the App

The skill answers with a link to the app, and the user goes on there. The link
is the address users open anyway - a tile of the Fiori Launchpad, or the app's
own URL with start parameters:

```
https://sap.example.com/sap/bc/z2ui5?app_start=Z2UI5_CL_MY_APP&kunnr=4711
```

The app reads the parameter with ``client->get_start_param( `kunnr` )``.
The app has to check the user's authorizations, as for any other start. This
fits a question such as "show me the open orders of customer 4711": Joule finds
the customer, the app shows the orders.

## Do Something in the System

An action calls a service of the ABAP system, and Joule reports the result.
That service is not the abap2UI5 app, but an OData service, for example of a
RAP business object, or an HTTP service with a REST description. Build and
authorize it like any other API of the system. The app and the service can
share the same business logic.

With [Agent-Operable Apps](/advanced/agents), an AI agent operates the
abap2UI5 app itself, as the user, over the Model Context Protocol (MCP).
Whether Joule Studio can use an MCP server directly is a question for the
current SAP documentation. If it cannot, use an action as above.

## What You Need

| | |
|---|---|
| SAP Build | Joule Studio, and a license to build and test skills |
| Joule | An entitlement to run skills in production |
| SAP BTP | A destination to the ABAP system; for an on-premise system, the Cloud Connector in between |
| ABAP system | For opening the app: nothing new. For an action: an OData service or an HTTP service with a REST description |

## Related

- [Agent-Operable Apps](/advanced/agents) - an AI agent works in the app
  over MCP
- [Developing with AI](/get_started/ai) - an assistant writes the app
- [Fiori Launchpad](/configuration/launchpad) - the tile a link can point at
