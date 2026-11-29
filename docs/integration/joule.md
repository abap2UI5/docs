---
outline: [2, 4]
description: Bring SAP Joule and an abap2UI5 app together - a Joule skill that opens the app with a link, or an action that calls a service of the ABAP system. What SAP Build needs, and where agent-operable apps fit in.
---
# SAP Joule

Joule is SAP's assistant: the user asks in a chat, and Joule answers or does
the work. What Joule can do is extended with skills, which you build in Joule
Studio, a part of SAP Build. A skill can bring the user to an abap2UI5 app, or
it can have something done in the ABAP system the app runs on. This page
shows where each of the two fits.

::: info A recipe, not a shipped feature
Nothing on this page has been tried in a Joule tenant. It follows SAP's
documentation of Joule Studio as of November 2026; check the current SAP Build
documentation before you build on it, and an
[issue](https://github.com/abap2UI5/docs/issues) helps the next reader.
:::

## What a Skill Can Reach

A Joule skill does not call a system directly. It calls an **action** of SAP
Build, and an action is made from an API that a destination on SAP BTP points
at: an OData service, or a REST API with a description of its operations.
The skill passes values to the action and reads what it returns.

An abap2UI5 app is neither of the two. It is a user interface, reached by a
URL, and every roundtrip carries the screen, not a business object. So a skill
works with an abap2UI5 app in one of two ways.

## Open the App

The simple way: the skill answers with a link to the app, and the user goes
on there. The link is the address users open anyway - a tile of the Fiori
Launchpad, or the app's own URL with its start parameters:

```
https://sap.example.com/sap/bc/z2ui5?app_start=Z2UI5_CL_MY_APP&vbeln=4711
```

Nothing changes on the ABAP side, and the app checks the user's
authorizations as it always does. This fits questions such as "show me the
open orders of customer 4711": Joule finds the customer, the app shows the
orders.

## Do Something in the System

The other way: an action calls a service of the ABAP system, and Joule
reports what came back. That service is not the abap2UI5 app. It is an OData
service, for example the one of a RAP business object, or an HTTP service with
a REST description, and it is built and authorized like any other API of the
system. The abap2UI5 app and the skill then share the same business logic
underneath: the user can work in the app, and Joule can call the same logic
from the chat.

[Agent-Operable Apps](/advanced/agents) go one step further: an AI agent
operates the abap2UI5 app itself, as the user, over the Model Context
Protocol (MCP). Whether Joule Studio can use an MCP server directly is a
question for the current SAP documentation. Until it can, an action needs an
OData service or a REST description in front of it.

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
