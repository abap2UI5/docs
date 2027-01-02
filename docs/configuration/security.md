---
outline: [2, 4]
description: How abap2UI5 keeps data on the server - one HTTP endpoint, SAP authentication and authorization, the Content-Security-Policy, response headers and CSRF.
---
# Security
This page says what reaches the browser, what the framework checks and what is
left to you. It shows how to change the Content Security Policy, the response
headers and the CSRF check. What to set before production is on the
[Go-Live Checklist](/configuration/productive_usage).

The framework's own
[security model](https://github.com/abap2UI5/abap2UI5/blob/main/docs/security.md)
names the check or test behind each guarantee. Report a vulnerability as
described in
[SECURITY.md](https://github.com/abap2UI5/abap2UI5/blob/main/SECURITY.md).

## HTTP Endpoint
abap2UI5 runs as an HTTP handler: on the node `/sap/bc/z2ui5` it brings, with
its handler class `z2ui5_cl_ui5_icf_handler`, or on a node of your own whose
handler class calls the abap2UI5 API.

## Authentication
Users log in at the ICF node, with their SAP user and password or by SSO. A
request that reaches the handler has passed SAP logon, and `sy-uname` is the
user. The logon procedure, SSO included, is configured on the node
([Basis Runbook](/configuration/runbook#sso-saml-kerberos)). abap2UI5 adds no
user store, no token and no session beyond the ICF session.
[Logout](/configuration/logout) says which sessions a logout has to end.

## Authorization
Check at the service node, in the app, or both: see
[Authorization](/configuration/authorization).

## What Leaves the Server
What the browser gets to see:

- **What is bound goes to the browser.** An attribute passed to `_bind( )` is
  part of the JSON model and is sent with the response. With two-way binding the
  client can write it back on the next roundtrip. Validate such a value in the
  app before it drives a database write or a dynamic `WHERE` clause. The same
  holds for the arguments of an event.
- **What is public but unbound stays on the server.** The model is built from
  the bound attributes only.
- **The whole instance goes into the draft.** Every attribute of the app class,
  whatever its visibility, is serialized into `Z2UI5_T_01` between two
  roundtrips. That [app draft](/get_started/glossary) stays in the database of
  the system, in a row bound to the user who wrote it.
- **An error shows its details.** The 500 body carries the exception chain, the
  app, event and draft context, the system ID, the ABAP release and the time. It
  never carries the host name, client or user. `check_hide_error_details`
  replaces it with a generic message.
- **Nothing else leaves.** abap2UI5 never sends ABAP code; the developer tools
  read the class source from ADT. The view is XML the app built. A follow-up
  action is data (an event name and its arguments), never code.

![The path of a request: browser, ICF node (logon and the S_ICF authorization), your handler class (an optional check of your own), the abap2UI5 handler (CSRF check, response headers and CSP from the exit class), and the app's main( ) with its own AUTHORITY-CHECK; the app draft is read from and written to table z2ui5_t_01](/configuration/request-path.svg)

## Threat Model
Everything that arrives from the browser is input. What the framework does with
it, and what is left to the app and to the operator:

| The client controls | What the framework does with it |
|---|---|
| The app class name (`app_start`, the hash route, the first POST) | refused before instantiation unless the class implements `z2ui5_if_app` - a type check, not an authorization. Which user may run which app is decided in the app's `main( )`; the ICF node decides who reaches the node at all - [Authorization](/configuration/authorization) |
| The draft id | not a secret: it travels in bookmark URLs and app-state links. A draft is readable only by the user who wrote it (`UNAME` in `Z2UI5_T_01`). With the id of another user, a link starts the app fresh and a roundtrip is answered with 410 *session expired* |
| The model delta | applied to the bound attributes and to nothing else; validation of the values is the app's |
| The event name and its arguments | dispatched to the app's `main( )` as sent, whether or not the view offers that event - an [authorization check](/configuration/authorization#app-level) therefore stands before the event branches |
| A `control_by_id` / `control_global` call it replays | logged and dropped when the method is outside the whitelists or on the denylist (`destroy`, `setModel`, `bind*`, `attach*`, `fireEvent`, `rerender`, `invalidate`, the generic aggregation and association mutators, anything starting with `_`). The lists guard the framework's own invariants; they are no security boundary |
| The launchpad startup parameters (`t_comp_params`) | handed to the app as data through `client->get( )`; what they mean is the app's decision |
| `X-Forwarded-Host` | compared against `Origin` by the CSRF check when `check_trust_forwarded_host` is on (the default, for proxies); a client can set the header itself, so an installation without a proxy switches it off |
| `Origin` / `Referer` | the [CSRF check](#cross-site-request-forgery-csrf), on by default: a cross-origin POST is rejected with 403 before any app logic runs |

The operator sets the following, all in the
[user exit](/advanced/extensibility/user_exits). Every snippet below is a method
of that one class:

- `check_hide_error_details`: the exception chain off the 500 body, and from
  1.153.0 on the developer tools closed
- `check_trust_forwarded_host`
- `check_csrf_active`
- the bootstrap source `cs_config-src`: whoever serves UI5 runs JavaScript in an
  authenticated session, a public CDN included
- the CSP and the response headers below

The [Admin Cockpit](/configuration/monitoring#admin-cockpit) reads all of them
off the running system as a traffic light.

The app has three duties that no framework setting replaces:

- the authorization check in `main( )`
- the validation of every bound value and event argument
- the decision what reaches the DOM: HTML in a message passes a sanitizer, and a
  link passes the message link policy, but do not put untrusted markup into a
  message

## Content-Security-Policy
abap2UI5 sends a Content Security Policy (CSP) by default. It restricts which
resources the browser loads and so blocks attacks like cross-site scripting
(XSS). It belongs to the page the ICF node serves: an app in the launchpad or in
another host page runs under the policy of that page. The default policy
([in full](#default-csp)):

- allows the app's own origin and the SAP and OpenUI5 CDN hosts. An installation
  that loads from another host adds it in the user exit, to the one directive
  that needs it.
- blocks plugin content (`object-src 'none'`) and restricts `<base>` to the app
  origin (`base-uri 'self'`).
- carries **no** `frame-ancestors`: browsers ignore it in a `<meta>` CSP. The
  `X-Frame-Options` [response header](#response-headers) forbids cross-origin
  framing instead.
- carries **no** `'unsafe-eval'` and no `'unsafe-inline'` for scripts. The
  page's one inline script is allowed by its SHA-256 hash, which the framework
  appends to `script-src` after the exit ran. So the browser refuses an injected
  `<script>`, an `onerror=` attribute or a `javascript:` URL.
- carries `'wasm-unsafe-eval'` in `script-src`: a script the page already runs
  may compile WebAssembly, and nothing else. The camera scanner of SAPUI5
  (`sap.ndc.BarcodeScannerButton`) needs it and stops with a `CompileError`
  without it. Keep it in a policy you write yourself.

UI5 from `1.84` on loads its modules without `eval()`. Only a popup on UI5
`1.71` to `1.82` can still need `'unsafe-eval'`
([Older releases](#older-releases-switching-unsafe-eval-on)).

### Default CSP
The default is defined in `z2ui5_cl_ui5_user_exit`; the framework appends the
hash of the page's inline script to `script-src` afterwards:
```xml
<meta http-equiv="Content-Security-Policy" content="default-src 'self' data: blob:
    ui5.sap.com *.ui5.sap.com sapui5.hana.ondemand.com *.sapui5.hana.ondemand.com
    openui5.hana.ondemand.com *.openui5.hana.ondemand.com sdk.openui5.org *.sdk.openui5.org schemas *.schemas;
    script-src 'self' 'wasm-unsafe-eval' ui5.sap.com *.ui5.sap.com sapui5.hana.ondemand.com *.sapui5.hana.ondemand.com
    openui5.hana.ondemand.com *.openui5.hana.ondemand.com sdk.openui5.org *.sdk.openui5.org;
    style-src 'self' 'unsafe-inline' ui5.sap.com *.ui5.sap.com sapui5.hana.ondemand.com *.sapui5.hana.ondemand.com
    openui5.hana.ondemand.com *.openui5.hana.ondemand.com sdk.openui5.org *.sdk.openui5.org;
    img-src 'self' data: blob: ui5.sap.com *.ui5.sap.com sapui5.hana.ondemand.com *.sapui5.hana.ondemand.com
    openui5.hana.ondemand.com *.openui5.hana.ondemand.com sdk.openui5.org *.sdk.openui5.org;
    media-src 'self' data: blob: ui5.sap.com *.ui5.sap.com sapui5.hana.ondemand.com *.sapui5.hana.ondemand.com
    openui5.hana.ondemand.com *.openui5.hana.ondemand.com sdk.openui5.org *.sdk.openui5.org;
    connect-src 'self' ui5.sap.com *.ui5.sap.com sapui5.hana.ondemand.com *.sapui5.hana.ondemand.com
    openui5.hana.ondemand.com *.openui5.hana.ondemand.com sdk.openui5.org *.sdk.openui5.org;
    worker-src 'self' blob:;
    object-src 'none'; base-uri 'self';"/>
```

`script-src` and `style-src` do not rely on the `default-src` fallback:
`default-src` carries `data:` and `blob:`, and a `data:` that falls through to
`script-src` is a well-known CSP bypass. `style-src` keeps `'unsafe-inline'`
because UI5 renders style attributes itself.

### Customizing the CSP
Adjust the CSP in the [user exit](/advanced/extensibility/user_exits). The exit
receives the default, so edit only the directive you need: a copy of the whole
tag is outdated after the next release.

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    " an installation that loads a library from another host
    REPLACE `script-src 'self'` IN cs_config-content_security_policy
       WITH `script-src 'self' cdn.example.com`.
    REPLACE `connect-src 'self'` IN cs_config-content_security_policy
       WITH `connect-src 'self' cdn.example.com`.

ENDMETHOD.
```

Allow an inline script of your own by its hash (`'sha256-…'`) in `script-src`,
in the same way. Avoid `'unsafe-inline'` there: every injected inline script
then runs, in every app of the endpoint. The framework leaves out its own hash
in that case, because a browser ignores `'unsafe-inline'` beside a hash.

### Older releases: switching `'unsafe-eval'` on
On UI5 `1.71` to `1.82` a popup is processed synchronously. A module that the
popup's XML only names in a binding type or a `core:require` is then evaluated
as a string, which needs `'unsafe-eval'`. The controls of the popup are loaded
before and do not need it. Switch it on in the exit, for `script-src` only:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    cs_config-src   = `https://ui5.sap.com/1.71/resources/sap-ui-core.js`.

    " UI5 1.71 to 1.82: a popup that names a module it has not loaded
    " evaluates it as a string
    REPLACE `script-src 'self'` IN cs_config-content_security_policy
       WITH `script-src 'self' 'unsafe-eval'`.

ENDMETHOD.
```

::: warning
The symptom without it is a popup that does not open, and in the browser console
an error like

```
EvalError: Evaluating a string as JavaScript violates the following Content
Security Policy directive because 'unsafe-eval' is not an allowed source of
script: script-src 'self' ui5.sap.com ...
```

From `1.84` on nothing needs it; leave the default alone there.
:::

### Sending the CSP as a Response Header
By default the CSP is a `<meta>` tag in the page. In production, send it as a
response header as well: the browser enforces a header before it parses the
page, and `frame-ancestors` works only there. Add one entry named
`Content-Security-Policy` to `t_security_header` in the user exit, with the
policy alone as its value, without the `<meta>` tag around it.

The `<meta>` tag stays, and the browser enforces **both**: a host or keyword you
need has to be in both.

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    " the policy for a system that serves UI5 itself - when UI5 comes from
    " another host, add that host to default-src, script-src, style-src,
    " img-src and connect-src
    APPEND VALUE #(
        n = `Content-Security-Policy`
        v = `default-src 'self' data: blob:; `             &&
            `script-src 'self' 'wasm-unsafe-eval'; `       &&
            `style-src 'self' 'unsafe-inline'; `           &&
            `img-src 'self' data: blob:; `                 &&
            `connect-src 'self'; worker-src 'self' blob:; ` &&
            `object-src 'none'; base-uri 'self'; `         &&
            `frame-ancestors 'self'` )
        TO cs_config-t_security_header.

ENDMETHOD.
```

The framework adds the hash of its own inline script to this header, as it
does for the `<meta>` tag. To try a policy without blocking anything, name the
entry `Content-Security-Policy-Report-Only` first and watch the browser
console.

## Response headers
abap2UI5 sets these headers on every response of the node by default:

| Header | Value | What it does |
|---|---|---|
| `X-Frame-Options` | `SAMEORIGIN` | forbids cross-origin framing, against clickjacking |
| `X-Content-Type-Options` | `nosniff` | the browser honors the declared content type instead of guessing one |
| `Referrer-Policy` | `strict-origin-when-cross-origin` | a cross-origin request leaks the origin, never the path or query |
| `Permissions-Policy` | `geolocation=(self), microphone=(self), camera=(self), payment=(), usb=()` | the device APIs abap2UI5 offers stay available to the app itself; payment and USB are off |
| `Cross-Origin-Resource-Policy` | `same-origin` | no other site may embed a response of the app as a resource |

They are the rows of `cs_config-t_security_header`. Change or drop one in the
[user exit](/advanced/extensibility/user_exits), for example when a proxy
already sets it:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    " keep everything the framework set, override one entry
    DELETE cs_config-t_security_header WHERE n = `Referrer-Policy`.
    APPEND VALUE #( n = `Referrer-Policy` v = `no-referrer` )
        TO cs_config-t_security_header.

ENDMETHOD.
```

Caching is not in the table: the page is checked against its `ETag` and answered
with a `304`, a frontend bundle asked for by its version is kept by the browser,
and every other response is `no-store`. An entry named `cache-control` overrides
that.

### Two headers only an HTTPS installation gets
`Strict-Transport-Security` and `Cross-Origin-Opener-Policy` are **not** in that
list, because abap2UI5 cannot see whether the node is reached over TLS. On a
plain-HTTP system the browser drops `Cross-Origin-Opener-Policy` and logs an
error on every app start:

```
The Cross-Origin-Opener-Policy header has been ignored, because the URL's
origin was untrustworthy.
```

Behind HTTPS, set both in the exit:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    " an installation served over HTTPS - sever cross-origin window
    " references and keep the browser on TLS
    APPEND VALUE #( n = `Cross-Origin-Opener-Policy` v = `same-origin` )
        TO cs_config-t_security_header.
    APPEND VALUE #( n = `Strict-Transport-Security` v = `max-age=31536000` )
        TO cs_config-t_security_header.

ENDMETHOD.
```

## Cross-Site Request Forgery (CSRF)
**CSRF protection is active by default**: a cross-origin POST is rejected with
`403` and the body `CSRF validation failed` before any app logic runs. The same
check covers the HEAD request that ends a stateful session.

- The host and port in the request's `Origin` header - or in `Referer` when
  there is no `Origin` - are compared with the `Host` header.
- By default the first entry of `X-Forwarded-Host` takes the place of `Host`
  when a proxy sent one (`cs_config-check_trust_forwarded_host`). Without a
  proxy, switch that field to `abap_false`.
- A request that carries neither `Origin` nor `Referer` passes: only an explicit
  mismatch is rejected.

When every click behind a proxy is answered with this 403, the proxy rewrites
`Host` without sending the original one. Let it pass the original host in
`X-Forwarded-Host` and keep the check on.

Only an endpoint that must accept POSTs from another site opts out in the
[user exit](/advanced/extensibility/user_exits):

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_post.

    " escape hatch - only disable this if your endpoint must accept cross-origin POSTs
    cs_config-check_csrf_active = abap_false.

ENDMETHOD.
```
