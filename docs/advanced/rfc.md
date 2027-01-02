---
outline: [2, 4]
description: The RFC Connector add-on - a consumer system forwards every abap2UI5 roundtrip through an SM59 RFC destination to the source system that runs the apps; installation, endpoints, limitations and who authenticates whom.
---
# RFC Connector

The [RFC Connector](https://github.com/abap2UI5-addons/connector-rfc) calls
abap2UI5 apps on one ABAP system from the browser of another. The browser talks
to a **consumer system**, which forwards every request through an SM59 RFC
destination to the **source system** where the apps run. The apps stay where
they are and run unchanged.

## When to use

- Frontend/backend split: the apps live on a system the users cannot reach
  directly; the consumer system is the one entry point they have.
- Older releases: abap2UI5 [downported](/advanced/downporting) to an older
  system, called from a newer one over RFC.
- Several systems behind one entry point, for example one launchpad that
  mixes on-stack apps with apps called over RFC.

## Architecture

The consumer system receives the browser request, forwards method, body, path
and query string through the RFC-enabled function module
`Z2UI5_FM_RFC_CONNECTOR` to the source system, and returns the body and HTTP
status of the response. The consumer system serves the UI5 bootstrap; the
source system needs neither an ICF node nor the UI5 libraries.

| System | Entry | Object |
| --- | --- | --- |
| Consumer | ICF node `/sap/bc/z2ui5_rfc` | `Z2UI5_CL_RFC_HANDLER` |
| Source | RFC-enabled function module | `Z2UI5_FM_RFC_CONNECTOR` (function group `Z2UI5_FG_RFC_CONNECTOR`) |
| Both | DDIC structures exchanged over RFC | `Z2UI5_S_RFC_REQ`, `Z2UI5_S_RFC_RES`, `Z2UI5_S_RFC_CONFIG` |

<img width="600" height="179" alt="abap2UI5 RFC Connector architecture across frontend and backend systems" src="https://github.com/user-attachments/assets/6f885f04-2b70-4cb3-83d0-123473b72262" />

## Installation

Requirements, from the add-on's README:

- Standard ABAP 7.50 or higher on both systems. NetWeaver 7.02 to 7.40 takes
  the branch `702`, together with abap2UI5 from its `702` branch.
- abap2UI5 1.143.0 or newer on both systems — the connector calls
  `z2ui5_cl_ui5_http_handler`, which first shipped with that release. URL
  parameters (`?z2ui5-bundle`, `app_start` for the user exit) are forwarded
  only when the consumer runs 1.147.0 or newer.
- On the consumer system an SM59 destination of type 3 to the source system
  that logs on as the calling user - see
  [Who authenticates whom](#who-authenticates-whom).

Steps, with abapGit:

1. Install abap2UI5 on both systems.
2. Install the connector repository (branch `main`) on **both** systems, the
   same version on each: consumer and source exchange the DDIC structures of
   the repository over RFC.
3. On the consumer system, set the constant `c_destination` of the handler class
   `Z2UI5_CL_RFC_HANDLER` to your destination; it is delivered as `NONE`.
4. On the consumer system, activate the ICF node `/sap/bc/z2ui5_rfc` in
   transaction SICF. The source system needs no ICF node.

Then open `.../sap/bc/z2ui5_rfc?app_start=<class>` of the **consumer system** in
the browser, with the name of an app class of the source system.
The consumer bootstraps UI5 for the source system's apps:

<img width="600" height="189" alt="UI5 bootstrap loaded from calling system while backend hosts the app logic" src="https://github.com/user-attachments/assets/8e7dd3dd-abd3-413f-8ec6-8a7a2be7a7ec" />

## Who authenticates whom

The browser authenticates against the consumer system's ICF node, like on any
abap2UI5 installation. The apps run on the source system as the user the RFC
destination logs on with, and their authorization checks run against that
user.

Configure the destination to log on as the calling user, with a trusted RFC
connection:

- a trust relationship in `SMT1` on the source system
- *Trusted System: Yes* and *Current User* in the destination's
  *Logon & Security*
- the authorization object `S_RFCACL` for the users

::: warning Never a fixed technical user
With user and password maintained in the destination, every browser user runs
every app as that one user: its authorizations apply to everyone, `sy-uname`
is the same for all, and abap2UI5 binds an app draft to the user who created
it - with one user for all, any user can resume another user's draft.
:::

## Limitations

- **Stateless apps only.** A stateful app (`client->set_session_stateful( )`)
  needs the ICF session of the system it runs on, and every RFC call gets a
  fresh context on the source system. Apps that keep their state in the draft
  table — the default — work unchanged.
- **Method, body, path, query string and status travel — headers do not.** A
  request header an app reads through the user exit on the source system does
  not arrive.
- **Response headers are the consumer's own.** Security headers a user exit
  adds on the source system do not reach the browser; change them in
  `Z2UI5_CL_RFC_HANDLER` (`get_security_headers`) as well. The page and the
  bundles carry no ETag, so a reload fetches them again.

## Troubleshooting

| Response | Cause |
| --- | --- |
| `RFC_CONNECTOR_ERROR - the source system could not be reached (subrc n)`, status 502 | The RFC call failed before it reached the source system: `sy-subrc` 2 is a communication failure (destination missing, logon refused, system down - run the connection and authorization test in `SM59`), `sy-subrc` 3 is no resources. |
| `RFC_CONNECTOR_ERROR - the call failed on the source system (subrc 1) …`, status 502 | A system failure on the source system, mostly a short dump (`ST22` there), often after the app's event ran and committed. Check the data before the user repeats a posting. |
| `CSRF validation failed - cross-origin POST rejected`, status 403 | The abap2UI5 CSRF check runs on the consumer node: the `Origin` or `Referer` of the POST does not match its host, typically behind a reverse proxy or web dispatcher that rewrites the host. Let the proxy pass the original `Host` on; the connector does not read `X-Forwarded-Host`. The constant `c_check_csrf` in `Z2UI5_CL_RFC_HANDLER` switches the check off. |

## Multi-System Launchpad

The same mechanism builds one Fiori Launchpad over apps installed on-stack and
apps called over RFC from other systems:

<img width="700" height="321" alt="Centralized Fiori Launchpad combining on-stack and RFC-triggered remote apps" src="https://github.com/user-attachments/assets/a010440d-bd82-46f9-b597-c3ad2273dbde" />

## Next Steps

- [HTTP Connector](/advanced/http) — the same approach over an HTTP
  destination
- [Fiori Launchpad](/configuration/launchpad) — the tile that opens an
  abap2UI5 endpoint
