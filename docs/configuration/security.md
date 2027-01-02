---
outline: [2, 4]
description: How abap2UI5 keeps data on the server - one HTTP endpoint, SAP authentication and authorization, the Content-Security-Policy, response headers and CSRF.
---
# Security
abap2UI5 is a backend-centric framework: the app runs in ABAP, the browser
renders what the backend sends. This page says what reaches the browser, what
the framework checks and what is left to you, and how to change the Content
Security Policy, the response headers and the CSRF check. What to set before
production is the [Go-Live Checklist](/configuration/productive_usage). The
framework's own
[security model](https://github.com/abap2UI5/abap2UI5/blob/main/docs/security.md)
names the check or test behind each guarantee, and
[SECURITY.md](https://github.com/abap2UI5/abap2UI5/blob/main/SECURITY.md) is
the disclosure process.

## HTTP Endpoint
abap2UI5 runs as an HTTP handler: the node `/sap/bc/z2ui5` it brings, with its
handler class `z2ui5_cl_ui5_icf_handler`, or a node of your own whose handler
class calls the abap2UI5 API. Users call this endpoint; its security is managed
like that of any other UI5 app.

## Authentication
The ICF (Internet Communication Framework) node handles authentication. Its
configuration is yours: visibility settings, login procedures and other security
settings. abap2UI5 adds no user store, no token and no session concept beyond
the ICF session. A request that reaches the handler has passed SAP logon, and
`sy-uname` is the user. SSO, SAML and Kerberos are the node's logon procedure,
configured as for any ICF service. [Logout](/configuration/logout) says which
sessions a logout then has to end.

## Authorization
Set authorization up at the app level or at the service node level: see
[Authorization](/configuration/authorization).

## What Leaves the Server
What the browser gets to see:

- **What is bound goes to the browser.** An attribute passed to `_bind( )` is
  part of the JSON model of the view and is sent with the response. Two-way
  binding means that the client can write it back on the next roundtrip. A value
  that drives a database write or a dynamic `WHERE` clause is validated in the
  app before it is used, as a screen field would be. The same holds for the
  arguments of an event.
- **What is public but unbound stays on the server.** The model is built
  from the bound attributes only; a public attribute no view binds is never
  serialized for the browser.
- **The whole instance goes into the draft.** Every attribute of the app class,
  whatever its visibility, is serialized into `Z2UI5_T_01` between two
  roundtrips. That [app draft](/get_started/glossary) stays on the server, in
  the database of the system, in a row bound to the user who wrote it.
- **Nothing else leaves.** The business logic is ABAP and is never sent. The
  view is XML the app built. A follow-up action is data (an event name and its
  arguments), never code. The 500 body carries the exception chain, the app,
  event and draft context, the system ID, the ABAP release and the time. It
  never carries the host name, client or user, and
  `check_hide_error_details` replaces it with a generic message.

![The path of a request: browser, ICF node (logon and the S_ICF authorization), your handler class (an optional check of your own), the abap2UI5 handler (CSRF check, response headers and CSP from the exit class), and the app's main( ) with its own AUTHORITY-CHECK; the app draft is read from and written to table z2ui5_t_01](/configuration/request-path.svg)

## Threat Model
What the framework guarantees, what the app has to do, and what the
operator sets - from the browser's side, where everything that arrives is
input:

| The client controls | What the framework does with it |
|---|---|
| The app class name (`app_start`, the hash route, the first POST) | refused before instantiation unless the class implements `z2ui5_if_app` - a type check, not an authorization. Which user may run which app is decided in the app's `main( )`, by design; the ICF node's authorization field decides who reaches the node at all - the three layers are on [Authorization](/configuration/authorization) |
| The draft id | not a secret: it travels in bookmark URLs and app-state links. Every read of `Z2UI5_T_01` is checked against the `UNAME` that wrote the row and refused when the user differs, so a leaked or guessed id loads nothing for another user: a link with it starts the app fresh, a roundtrip with it is answered with 410 *session expired* |
| The model delta | applied to the bound attributes and to nothing else; validation of the values is the app's |
| The event name and its arguments | dispatched to the app's `main( )` as sent, whether or not the view offers that event - an [authorization check](/configuration/authorization#app-level) therefore stands before the event branches |
| A `control_by_id` / `control_global` call it replays | a method outside the whitelists, or on a denylist of framework-hostile methods (`destroy`, `setModel`, `bind*`, `attach*`, `fireEvent`, `rerender`, `invalidate`, the generic aggregation and association mutators, anything starting with `_`), is logged and dropped - the backend is the trusted driver, the lists guard the framework's own invariants rather than form a security boundary |
| The launchpad startup parameters (`t_comp_params`) | handed to the app as data through `client->get( )`; what they mean is the app's decision |
| `X-Forwarded-Host` | compared against `Origin` by the CSRF check when `check_trust_forwarded_host` is on (the default, for proxies); a client can set the header itself, so an installation without a proxy switches it off |
| `Origin` / `Referer` | the [CSRF check](#cross-site-request-forgery-csrf), on by default: a cross-origin POST is rejected with 403 before any app logic runs |

The operator sets the following, all in the
[user exit](/advanced/extensibility/user_exits). Every snippet on this page is
a method of that one class:

- `check_hide_error_details`: the exception chain off the 500 body, and from
  1.153.0 on the developer tools closed
- `check_trust_forwarded_host`
- `check_csrf_active`
- the bootstrap source `cs_config-src`: a public CDN serves the whole JavaScript
  runtime into an authenticated session
- the CSP and the response headers below

The Admin Cockpit reads all of them off the running system as a traffic light -
[Monitoring](/configuration/monitoring#admin-cockpit).

The app has three duties that no framework setting replaces: the authorization
check in `main( )`, the validation of every bound value and event argument, and
the decision what reaches the DOM. HTML in a message passes a sanitizer, and a
link passes the message link policy. Still, do not put untrusted markup into a
message.

## Content-Security-Policy
abap2UI5 uses a Content Security Policy (CSP) by default. It restricts which
resources the browser can load and so blocks attacks like cross-site scripting
(XSS) and data injection. It belongs to the page the ICF node serves: an app in
the launchpad or in another host page runs under the policy of that page. The
default policy, shown in full [below](#default-csp):

- allows a fixed set of trusted sources: the SAP and OpenUI5 CDN hosts, and
  nothing else. An installation that loads from another host adds it in the user
  exit, to the one directive that needs it.
- carries two hardening directives — `object-src 'none'` and `base-uri 'self'` —
  that block plugin content and restrict `<base>` to the app origin.
- carries **no** `frame-ancestors`: browsers ignore that directive in a `<meta>`
  CSP and log a console warning about it. Cross-origin framing is forbidden by
  the `X-Frame-Options` response header instead; see
  [Response headers](#response-headers).

The default carries **no** `'unsafe-eval'` and no `'unsafe-inline'` for scripts:
nothing abap2UI5 ships evaluates code, and UI5 from `1.84` on loads its modules
without `eval()`. The page's one inline script is allowed by its SHA-256 hash,
which the framework appends to `script-src` after the exit ran. So the browser
refuses an injected `<script>`, an `onerror=` attribute or a `javascript:` URL.
Only a popup on UI5 `1.71` to `1.82` can still need `'unsafe-eval'` — see
[Older releases](#older-releases-switching-unsafe-eval-on) below.

What `script-src` does carry is `'wasm-unsafe-eval'`. It lets a script the page
already runs compile WebAssembly and nothing else — a string still never becomes
code. The camera scanner of SAPUI5 (`sap.ndc.BarcodeScannerButton`) decodes the
picture with WebAssembly, and without the keyword it stops with a
`CompileError`. A policy you write yourself in the exit has to keep it for the
scanner.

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

`script-src` and `style-src` are written out and not left to the `default-src`
fallback: `default-src` carries `data:` and `blob:` for images, fonts and media,
and a `data:` that falls through to `script-src` is a well-known CSP bypass.
`style-src` keeps `'unsafe-inline'` because UI5 renders style attributes itself.

### Customizing the CSP
Adjust the CSP in the [user exit](/advanced/extensibility/user_exits). The exit
runs after the framework fills in the default, so edit only the directive you
need and do not replace the whole tag. A copy of the tag is outdated after the
next release; an edit is not:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    " an installation that loads a library from another host
    REPLACE `script-src 'self'` IN cs_config-content_security_policy
       WITH `script-src 'self' cdn.example.com`.
    REPLACE `connect-src 'self'` IN cs_config-content_security_policy
       WITH `connect-src 'self' cdn.example.com`.

ENDMETHOD.
```

A `script-src` that names `'unsafe-inline'` itself is left without the hash of
the page's inline script — `'unsafe-inline'` would be ignored beside a hash
anyway.

### Older releases: switching `'unsafe-eval'` on
On UI5 `1.71` to `1.82` a popup is processed synchronously. A module that the
popup's XML only names in a binding type or a `core:require` is then fetched and
evaluated as a string on the spot. The frontend loads the popup's controls
asynchronously first, so the shipped popups stay clean — but a module it cannot
see from the XML still needs `'unsafe-eval'` on those releases. Such an
installation switches it on in the same exit, for `script-src` only:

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
By default the CSP is a `<meta>` tag in the page. A productive installation
sends it as a response header as well: the browser enforces a header before it
parses the first byte of the page, and `frame-ancestors` works only there. Add
one entry named `Content-Security-Policy` to `t_security_header` in the user
exit. Its value is the policy alone, without the `<meta>` tag around it. The
`<meta>` tag stays, and the browser enforces **both**: a host or keyword you
need has to be in the two of them.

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
Some hardening only works in a response header, not in a `<meta>` CSP. abap2UI5
sets these on every response of the node by default:

| Header | Value | What it does |
|---|---|---|
| `X-Frame-Options` | `SAMEORIGIN` | forbids cross-origin framing. This, not the CSP, is where clickjacking protection lives: `frame-ancestors` in a `<meta>` CSP is ignored by browsers |
| `X-Content-Type-Options` | `nosniff` | the browser honors the declared content type instead of guessing one |
| `Referrer-Policy` | `strict-origin-when-cross-origin` | a cross-origin request leaks the origin, never the path or query |
| `Permissions-Policy` | `geolocation=(self), microphone=(self), camera=(self), payment=(), usb=()` | the device APIs abap2UI5 offers stay available to the app itself; payment and USB are off |
| `Cross-Origin-Resource-Policy` | `same-origin` | no other site may embed a response of the app as a resource |

They live in `cs_config-t_security_header` and are set in the same
[user exit](/advanced/extensibility/user_exits) as the CSP, so an installation
behind a proxy that already sets one of them can drop or change it. Caching is
not among them, because the handler decides it per verb. The page is checked
against its `ETag` and answered with a `304`, a frontend bundle asked for by
its version is kept by the browser, and every other response is `no-store`. An
exit entry named `cache-control` still wins over that. To override one entry:

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_get.

    " keep everything the framework set, override one entry
    DELETE cs_config-t_security_header WHERE n = `Referrer-Policy`.
    APPEND VALUE #( n = `Referrer-Policy` v = `no-referrer` )
        TO cs_config-t_security_header.

ENDMETHOD.
```

### Two headers only an HTTPS installation gets
`Strict-Transport-Security` and `Cross-Origin-Opener-Policy` are **not** in that
list: they belong to a deployment served over TLS, and abap2UI5 cannot see from
inside the ICF node whether it is one. On a plain-HTTP system the browser drops
`Cross-Origin-Opener-Policy` and logs an error on every app start:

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
  when a proxy sent one (`cs_config-check_trust_forwarded_host`). An
  installation without a proxy makes the check stricter by switching that field
  to `abap_false`.
- A request that carries neither `Origin` nor `Referer` passes: only an explicit
  mismatch is rejected.

When every click behind a proxy is answered with this 403, the proxy rewrites
`Host` without sending the original one. Let it pass the original host in
`X-Forwarded-Host` and keep the check on. Only an endpoint that must accept
POSTs from another site opts out in the
[user exit](/advanced/extensibility/user_exits):

```abap
METHOD z2ui5_if_ui5_exit~set_config_http_post.

    " escape hatch - only disable this if your endpoint must accept cross-origin POSTs
    cs_config-check_csrf_active = abap_false.

ENDMETHOD.
```
