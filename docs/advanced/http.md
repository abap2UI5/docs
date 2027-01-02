---
outline: [2, 4]
description: The HTTP Connector add-on - a consumer system forwards every abap2UI5 roundtrip through an SM59 HTTP destination to the source system that runs the apps; installation, the two ICF nodes, limitations and who authenticates whom.
---
# HTTP Connector

The [HTTP Connector](https://github.com/abap2UI5-addons/connector-http) calls
abap2UI5 apps on one ABAP system from the browser of another. It works like the
[RFC Connector](/advanced/rfc) but over an HTTP destination. The browser talks
to a **consumer system**, which forwards every request through an SM59
destination to the **source system** where the apps run.

## When to use

- Frontend/backend split: the apps live on a system the users cannot reach
  directly; the consumer system is the one entry point they have.
- Older releases: abap2UI5 [downported](/advanced/downporting) to an older
  system, called from a newer one.
- Networks where HTTP is routed — through a reverse proxy, a gateway or a
  firewall rule — and RFC is not.

## Architecture

The consumer system receives the browser request, forwards method, body and
query string over HTTP to the source system and returns the body and HTTP
status of the response. The consumer system serves the UI5 bootstrap; the
source system exposes one ordinary abap2UI5 endpoint.

| System | ICF node | Handler |
| --- | --- | --- |
| Consumer | `/sap/bc/z2ui5_http` | `Z2UI5_CL_HTTP_CON_HANDLER` |
| Source | `/sap/bc/z2ui5_http_srv` | `Z2UI5_CL_HTTP_CON_SERVER` — an ordinary abap2UI5 endpoint calling `z2ui5_cl_ui5_http_handler` |

## Installation

Requirements, from the add-on's README:

- Standard ABAP 7.50 or higher on both systems. NetWeaver 7.02 to 7.40 takes
  the branch `702`, together with abap2UI5 from its `702` branch.
- abap2UI5 on both systems. The **consumer** needs 1.147.0 or newer: the
  connector forwards the raw query string, which `z2ui5_cl_ui5_util_http`
  hands out since that release. The **source** needs 1.143.0 or newer, the
  first release with `z2ui5_cl_ui5_http_handler`.
- On the consumer system an SM59 destination of type G or H to the source
  system, with path prefix `/sap/bc/z2ui5_http_srv/` and a logon that
  propagates the calling user - see
  [Who authenticates whom](#who-authenticates-whom).

Steps, with abapGit:

1. Install abap2UI5 on both systems.
2. Install the connector repository, branch `standard`, on **both** systems.
   (The `cloud` branch is an unmaintained prototype from 2025-11, consumer
   side only, without CI.)
3. On the consumer system, set the constant `c_destination` of the handler class
   `Z2UI5_CL_HTTP_CON_HANDLER` to your destination; it is delivered as `NONE`.
   The constant `c_url` is an alternative that is read only while
   `c_destination` is `NONE`. The handler adds no logon to a call by URL, so
   the calling user does not reach the source system this way.
4. Activate the ICF nodes in transaction SICF: `/sap/bc/z2ui5_http` on the
   **consumer** system, `/sap/bc/z2ui5_http_srv` on the **source** system.

Then open `.../sap/bc/z2ui5_http?app_start=<class>` of the **consumer system** in
the browser, with the name of an app class of the source system.

## Who authenticates whom

The browser authenticates against the consumer system's ICF node
`/sap/bc/z2ui5_http`, like on any abap2UI5 installation. The apps run on the
source system as the user the destination logs on with, and their
authorization checks run against that user.

Configure the destination to log on as the calling user, in one of two ways:

- logon with an SAP assertion ticket: *Send SAP Logon Ticket* / current user in
  `SM59` *Logon & Security*, with the two systems trusting each other in
  `STRUSTSSO2`
- principal propagation / SSO where the landscape provides it

::: warning Never a fixed technical user
With user and password maintained in the destination, every browser user runs
every app as that one user. Its authorizations apply to everyone, `sy-uname` is
the same for all, and any user can resume another user's app draft, because a
draft is bound to the user who created it.
:::

The source node is an abap2UI5 endpoint in its own right — secure it like the
one on the consumer system, see [Security](/configuration/security).

## Limitations

- **Stateless apps only.** A stateful app (`client->set_session_stateful( )`)
  needs the ICF session of the system it runs on. The consumer opens a new HTTP
  connection per request. It does not forward the `sap-contextid` header the
  frontend uses to address that session. Apps that keep their state in the draft
  table — the default — work unchanged.
- **Method, body, query string and status travel — headers and the consumer's
  path do not.** No request header of the browser reaches the source system,
  and its [user exit](/advanced/extensibility/user_exits) sees the path of the
  source node.
- **Response headers are the consumer's own.** Security headers a user exit
  adds on the source system do not reach the browser; change them in
  `Z2UI5_CL_HTTP_CON_HANDLER` (`get_security_headers`) as well. The page and
  the bundles carry no ETag, so a reload fetches them again.

## Troubleshooting

| Response | Cause |
| --- | --- |
| `HTTP_CONNECTOR_ERROR - the source system could not be reached`, status 502 | The call failed before the source system answered: destination missing or not authorized, host unreachable. Run the connection test in `SM59` and read the ICM trace (`SMICM`) of the consumer system. |
| `HTTP_CONNECTOR_ERROR - the source system did not answer in time …`, status 504 | The call reached the source system and timed out. The app's event may have run and committed there: check the data before the user repeats a posting. The wait is the ICM default (`PROCTIMEOUT` of `icm/server_port_<n>`) or the timeout of the destination. |
| `HTTP_CONNECTOR_ERROR - the source system answered without a status code`, status 502 | A response came back without a status line. Check what answers on the URL or path prefix of the destination, and the ICM trace of the consumer system. |
| `CSRF validation failed - cross-origin POST rejected`, status 403 | The abap2UI5 CSRF check runs on the consumer node: the `Origin` or `Referer` of the POST does not match its host, typically behind a reverse proxy or web dispatcher that rewrites the host. Let the proxy pass the original `Host` on; the connector does not read `X-Forwarded-Host`. The constant `c_check_csrf` in `Z2UI5_CL_HTTP_CON_HANDLER` switches the check off. |

## Next Steps

- [RFC Connector](/advanced/rfc) — the same approach over an RFC destination
- [Security](/configuration/security) — what to check on both ICF nodes
