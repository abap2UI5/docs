---
outline: [2, 4]
description: ajson, the open-source JSON library abap2UI5 ships under its own namespace for every request and response, and why it replaced /UI2/CL_JSON.
---
# ajson

The JSON between the browser and the backend is written and read by the open-source library [ajson](https://github.com/sbcgua/ajson), which abap2UI5 ships as a copy of its own. App code does not call it.

It replaced SAP's `/UI2/CL_JSON`, whose key behavior varied across releases. ajson needs no SAP API that depends on the release and works from NW 7.02 to ABAP Cloud; `/ui2/cl_json` is not released for ABAP Cloud, and `xco_cp_json` is missing on 7.02.

## It is the framework's engine, not an API for your app

ajson serializes the model on every roundtrip and reads the delta back: the model service (`z2ui5_cl_ui5_srv_mdl_out`, `z2ui5_cl_ui5_srv_model_in`) is built on it, and so is `_bind( json = abap_true )`.

What ships under `z2ui5_cl_ui5_ajs` is a **vendored copy** of an external project (`src/00/01`), not a contract abap2UI5 owns. It sits outside the released API, it is resynced from upstream automatically (see below), and a resync is free to change it. An app that calls it binds itself to whatever the mirror looks like today; the abap2UI5 linter reports such a call as `non-released-api`.

::: warning Do not call it from app code
Nothing in an app class should name `z2ui5_cl_ui5_ajs`, `z2ui5_cx_ui5_ajs_error`, `z2ui5_if_ui5_ajs_map` or `z2ui5_if_ui5_ajs_filter`. There is no released JSON parser to use instead, on purpose — see [JSON is built and read by hand](/resources/deprecations#json-is-built-and-read-by-hand) for what to write in both directions.
:::

## Automatic Updates

ajson updates and bug fixes reach abap2UI5 through the [mirror-ajson](https://github.com/abap-util/mirror-ajson) repository of [`abap-util`](https://github.com/abap-util/technical-api), which renames ajson to the `zabaputil_` prefix and applies a few local patches. Once a month a GitHub Actions workflow of the framework takes the objects abap2UI5 uses from `abap-util`, renames them to its own names (`zabaputil_cl_util_ajs` becomes `z2ui5_cl_ui5_ajs`) and opens a pull request with the difference. `abap-util` vendors the same mirror, so the two copies differ only in their names. Your system gets the new copy with the next abap2UI5 release you pull.
