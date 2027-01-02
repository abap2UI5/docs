---
outline: [2, 4]
description: What in abap2UI5 has a successor - what still compiles, what moved to abap2UI5-ext and what is removed, each with what to write instead, old and new code side by side.
---
# Deprecations

Everything in abap2UI5 that has a successor, with the old and the new code next
to each other. Use it when a class no longer activates after an upgrade, or
before you upgrade. The page has three parts: what is obsolete and
[still compiles](#obsolete-still-compiles), what
[moved to abap2UI5-ext](#moved-to-abap2ui5-ext) and compiles with that
repository installed, and what is [removed](#removed).

::: tip Not the same as deprecated UI5 controls
This page is about **abap2UI5's own** API. Controls SAP has deprecated in UI5
itself, such as `sap.ui.commons`, are not listed here. The framework passes your
XML through unchanged. The [linter](/advanced/linter) reports them against the
release *your* system runs, and
[ui5.sap.com/#/api/deprecated](https://ui5.sap.com/#/api/deprecated) is SAP's
list.
:::

## Start with the linter

The [abap2UI5 linter](https://github.com/abap2UI5/linter) finds most of what
this page lists, without an SAP system, and rewrites the mechanical corrections
in place:

```sh
npx @abap2ui5/linter src --fix          # correct what is mechanical, report the rest
npx @abap2ui5/linter src --fix-dry-run  # show what it would change, write nothing
```

| Finding | Covers | `--fix` |
|---|---|---|
| `obsolete-binder` | `_bind_edit( )` | rewrites to `_bind( )` — except a call carrying `custom_mapper_back` / `custom_filter_back`, which is reported only |
| `obsolete-model-update` | the five `*_model_update( )` methods | deletes the call |
| `obsolete-frontend-event` | `_event_client( )` | rewrites to `follow_up_action( )` |
| `unconverted-abap-boolean` | an ABAP boolean written into a view as `'X'` | moves it onto `a( b = … )` |
| `non-released-api` | anything outside the released `src/02` package | reported only |
| `removed-api` | a removed name no row above covers — a class, a `client->` method, a `cs_event` constant, a parameter — with the release that removed it and what to write instead | reported only |

A run is safe to repeat.

## Version status

The released version is **1.153.0**. An entry marked *next release* is on `main`
but not in a release yet. Three are *next release*, removed on `main` and listed
under 1.154.0: the [app test harness](#ui5-test) `z2ui5_cl_ui5_test`, the
[Excel and scan controls](#bridge-controls) and the
[outbound HTTP client](#http-client) of `z2ui5_cl_ui5_util_http`. 1.153.0
deprecated the three and is the last release that carries them; it also removed
[windowed tables](#windowed-tables).

The rule is **deprecate first, remove in a later release.** The deprecating
release marks the name obsolete in the code, lists it here and opens a GitHub
issue that names the replacement. The line of the removal in the release notes
starts with `BREAKING:` and links that issue. To defer a migration, stay on the
previous release tag until your code has moved over.

Each entry is in one of three states:

- [still in the core](#obsolete-still-compiles): marked obsolete, compiles on
  1.153.0 as it is. The table shows a bare release number.
- [moved to abap2UI5-ext](#moved-to-abap2ui5-ext) (**moved out**): frozen,
  compiles only with [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext)
  installed next to abap2UI5.
- [removed](#removed): gone from every repository, a call does not compile.

A name that was deprecated in one release and moved out in a later one has a row
for each.

The rows that name ABAP API and nothing else are also published as data:
[deprecations.json](https://abap2ui5.github.io/docs/api/deprecations.json).

| What you have | What to write | Status |
|---|---|---|
| `window_bind_tab( )` | `_bind( )` on the rows on screen, and an event that reads the next page - see [Paging in the App](../cookbook/model/tables#paging-in-the-app) | **removed**, 1.153.0 |
| the types and the constant of a window request: `ty_s_window_request`, `cs_window_reason`, `ty_t_bind_tab_sort`, `ty_t_bind_tab_filter` | nothing - they go with `window_bind_tab( )` | **removed**, 1.153.0 |
| `z2ui5_cl_ui5_test` | `z2ui5_cl_frontend_sim` of [headless-frontend](https://github.com/abap2UI5/headless-frontend), installed with abapGit next to abap2UI5 - see [App test harness](#ui5-test) | deprecated 1.153.0, **removed**, 1.154.0 |
| the custom controls `z2ui5.cc.ExcelBridge` and `z2ui5.cc.NativeBridgeScan` | `z2ui5_cci.cc.ExcelBridge` / `z2ui5_cci.cc.NativeBridgeScan` of [custom-controls](https://github.com/abap2UI5-addons/custom-controls) - same properties and events, a new namespace - see [Excel and scan controls](#bridge-controls) | deprecated 1.153.0, **removed**, 1.154.0 |
| the outbound HTTP client of `z2ui5_cl_ui5_util_http`: `client_create( )`, `client_call( )`, `client_request( )` | a client of your own (`cl_http_client`, `cl_web_http_client_manager`), or the same methods of [abap-util](https://github.com/abap-util/technical-api) or [ui-toolkit](https://github.com/abap2UI5-addons/ui-toolkit) - see [Outbound HTTP client](#http-client) | deprecated 1.153.0, **removed**, 1.154.0 |
| `window_bind_tab( t_sort = … t_filter = … )` | `_bind( )` on the rows on screen - the method itself went with 1.153.0, see [Paging in the App](../cookbook/model/tables#paging-in-the-app) | **removed**, 1.151.0 |
| `window_get_row( )` | the index of the row on screen is its index in the table | **removed**, 1.151.0 |
| `cs_event-offline_queue` | delete the call - an event without a network ends in the error dialog with *Retry* | **removed**, 1.151.0 |
| `view_model_update( )`, `nest_view_model_update( )`, `nest2_view_model_update( )`, `popup_model_update( )`, `popover_model_update( )` | delete the call | deprecated 1.143.0, **removed**, 1.151.0 |
| `_event_client( )` | `follow_up_action( )` | deprecated 1.143.0, **removed**, 1.152.0 |
| `_bind_edit( )` | `_bind( )` | deprecated 1.142.0, **removed**, 1.151.0 |
| `_bind( custom_mapper = … custom_filter = … )` | `omit_initial` / `omit_initial_paths` / `json`, or shape it in ABAP | deprecated 1.143.0, **removed**, 1.152.0 |
| `z2ui5_if_ui5_llm`, `z2ui5_cl_ui5_llm`, `z2ui5_cx_ui5_llm` | `z2ui5_cl_agent_llm=>create( )` of the [agent add-on](https://github.com/abap2UI5-addons/mcp-app-endpoint) | **removed**, 1.152.0 |
| `_bind( view = … )` | omit the parameter | **removed**, 1.144.1 |
| the view slot as the second `t_arg` entry of `cs_event-control_by_id` | the `view` parameter of `follow_up_action( )` | **removed** |
| `cs_event-keyboard_set_mode` | the bound `inputMode` property of `z2ui5.cc.InputExt` — see [Soft Keyboard](../cookbook/browser_interaction/soft_keyboard) | **removed**, 1.144.1 |
| `cs_event-nav_container_to` (and its `nest_` / `nest2_` / `popup_` / `popover_` variants) | `cs_event-control_by_id` with method `to`, the slot as the `view` parameter | **removed**, 1.144.1 |
| `Z2UI5_T_02` (the DDIC structure) | name a type your own system has | **removed**, 1.144.1 |
| `cs_event-image_editor_popup_close` | `_event( arg = `$controller.slotValue('POPUP','myEditor','getImagePngDataURL')` )` plus the app's own `popup_destroy( )` | **removed**, 1.144.1 |
| `z2ui5_if_app~check_sticky` / `z2ui5_if_app~check_initialized` | `set_session_stateful( )` / `check_on_init( )` | **removed**, 1.143.0 |
| `set_nav_back( )` / `set_nav_routing( )` | `follow_up_action( )` | **removed**, 1.143.0 |
| `cs_event-nav_to_route` | `nav_app_call( )` | **removed**, 1.143.0 |
| `cs_event-history_back` | `nav_app_leave( )` or `cs_event-hash_back` | **removed**, 1.143.0 |
| `client->get( )-viewname` | delete the read | **removed**, 1.143.0 |
| `Formatter.round2DP` and four siblings | compute it in ABAP | **removed**, 1.143.0 |
| `z2ui5_cl_util_api*`, `z2ui5_cl_pop_bal` | `z2ui5_cl_util` / `z2ui5_cl_util_ext` | **removed**, 1.142.0 |
| `cs_event-wizard_set_next_step` | two `control_by_id` calls | **removed**, 1.144.1 |
| `z2ui5_cl_xml_view` | `z2ui5_cl_ui5_view_builder` | 1.143.0 |
| `z2ui5_cl_pop_*` (the built-in popups) | `z2ui5_cl_utk_pop_*` from the [ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit) | 1.142.0 |
| `z2ui5.Util`, `z2ui5.Formatter`, module `z2ui5/Util` | `core:require` of `z2ui5/model/formatter` | **removed**, 1.145.0 |
| `cs_event-z2ui5` | a custom control in `z2ui5_ccc`, called by `cs_event-control_by_id` | **removed**, 1.145.0 |
| `z2ui5_cl_pop_js_loader` | a custom control in `z2ui5_ccc` | **removed**, 1.145.0 |
| custom JS reading `window.z2ui5` | nothing - the global is gone | **removed**, 1.145.0 |
| `custom_js` in the user exit's HTTP config | a custom control in `z2ui5_ccc` | **removed**, 1.145.0 |
| raw JavaScript in `follow_up_action( )` | `cs_event-control_global`, `cs_event-control_by_id`, `cs_event-hash_back`, or a custom control in `z2ui5_ccc` | **removed**, 1.145.0 |
| `cs_config-title` | `cs_event-set_title` | **removed**, 1.145.0 |
| `z2ui5_cl_util*`, `z2ui5_cx_util_error`, `Z2UI5_T_91` (the table) | install [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) next to abap2UI5 — see [Utility classes](#utility-classes) | **moved out**, 1.149.0 |
| `z2ui5_cl_xml_view`, `z2ui5_cl_xml_view_cc`, `z2ui5_if_types`, `z2ui5_cl_pop_*` (the built-in popups) | install [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) next to abap2UI5 — see [Utility classes](#utility-classes) | **moved out**, 1.151.0 |
| the invisible custom controls `z2ui5.cc.Timer`, `Focus`, `Scrolling`, `Title`, `LPTitle`, `Favicon`, `History`, `Info` | a frontend event, `timer_set( )` or `client->get( )` — see [Invisible custom controls](#invisible-custom-controls) | **removed**, 1.149.0 |
| `z2ui5_if_types=>…` | the same type on the object that uses it | 1.144.0 |
| `z2ui5_if_exit` | `z2ui5_if_ui5_exit` — see the section below | **removed**, 1.151.0 |
| `z2ui5_cl_http_handler` (the handler class an ICF node names) | `z2ui5_cl_ui5_http_handler` - same methods, it was an empty subclass | **removed**, 1.151.0 |
| `set_push_state( )`, `cs_event-set_push_state` | `hash_set( )`, `cs_event-hash_set` | **removed**, 1.144.1 |
| `set_app_state_active( )`, `cs_event-set_app_state_active` | `app_state_set_active( )`, `cs_event-app_state_set_active` | **removed**, 1.144.1 |
| `cs_event-set_nav_routing` | `cs_event-hash_routing` | **removed**, 1.144.1 |
| `cs_event-clipboard_app_state` | `app_state_get_href( )` + `cs_event-clipboard_copy` | **removed**, 1.144.1 |
| `_event( s_ctrl-check_allow_multi_req )` | `s_ctrl-check_queue_last` | **removed**, 1.144.1 |
| the UI5 options of `message_toast_display( )` / `message_box_display( )` | set them on the control, through `cs_event-control_global` | **removed**, 1.144.1 |

## Still in the core: compiles {#obsolete-still-compiles}

Code that uses one of these activates on 1.153.0 with nothing else installed.
Each entry names the issue that tracks its removal, which comes in a later
release.

No entry is in this state on `main` right now: the three names 1.153.0
deprecated still compile there and are [removed](#removed) on `main`.

## Moved to abap2UI5-ext: compiles with it installed {#moved-to-abap2ui5-ext}

These objects are frozen and left the framework: the utilities with 1.149.0, the
rest with 1.151.0. Code that names one activates only with
[abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) installed next to
abap2UI5 - same names, unchanged code. Each section names the successor to write
for anything new.

### `z2ui5_cl_xml_view` → `z2ui5_cl_ui5_view_builder`

`z2ui5_cl_ui5_view_builder` replaces the typed wrapper methods of
`z2ui5_cl_xml_view`. It has no method per control and writes any UI5 XML as it
is.

```abap
" old
DATA(view) = z2ui5_cl_xml_view=>factory( ).
view->page( title = `Hello` )->button( text = `Go` press = client->_event( `GO` ) ).

" new
DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
    )->ele( n = `View` ns = `mvc`
        )->a( n = `xmlns`     v = `sap.m`
        )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`
        )->ele( `Page`
            )->a( n = `title` v = `Hello`
            )->tag( `Button`
                )->a( n = `text`  v = `Go`
                )->a( n = `press` v = client->_event( `GO` ) ).

client->view_display( view->stringify( ) ).
```

`ele( )` adds a child and descends into it, `tag( )` adds one and stays, `a( )`
sets an attribute on the element it follows, `end( )` ascends. Give an element
its attributes before its first child: `a( )` applies to the element the chain
is **pointing at**.

::: tip Released in 1.143.0 — and nothing you have has to be rewritten
`z2ui5_cl_xml_view` and `z2ui5_cl_xml_view_cc` are **frozen, not removed**: with
[abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) installed next to
abap2UI5, a view that works today never has to be touched. Frozen means no new
controls and no new properties. Write the current builder for anything new, and
migrate an old view when you are editing it anyway.

On 1.142.0 or older the typed builder is what you have; the chain above needs
1.143.0.
:::

::: tip It was called `z2ui5_cl_ai_xml` for a while
That class is gone; write `z2ui5_cl_ui5_view_builder`.
:::

### Built-in popups → ui-toolkit add-on

The built-in popup apps (`z2ui5_cl_pop_table`, `z2ui5_cl_pop_to_confirm`,
`z2ui5_cl_pop_messages`, `z2ui5_cl_pop_get_range`, …) are frozen and ship, since
1.151.0, from [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext). Their
successor is the
[ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit), versioned on
its own.

```abap
" old - the frozen built-in
z2ui5_cl_pop_to_confirm=>factory( `Delete this entry?` )

" new - the add-on, installed separately with abapGit
z2ui5_cl_utk_pop_confirm=>factory( `Delete this entry?` )
```

The prefix is always new, and the rest of a name can differ:
`z2ui5_cl_pop_to_confirm` is `z2ui5_cl_utk_pop_confirm`,
`z2ui5_cl_pop_get_range` is `z2ui5_cl_utk_pop_range`. The add-on's README lists
every popup.

The popups add-on (`z2ui5_cl_popup_*`), layout-management and range-filter are
no longer developed either; ui-toolkit replaces all three. Their repositories
carry the prefix `legacy-`
([legacy-popups](https://github.com/abap2UI5-addons/legacy-popups)), and code on
their names keeps compiling with them installed.
[Switching from layout-management, popups or range-filter](https://github.com/abap2UI5-addons/ui-toolkit#switching-from-layout-management-popups-or-range-filter)
in ui-toolkit's README has the table from every old name to the new one. See
[Add-ons](/resources/addons).

### `z2ui5_if_types` → the object that uses the type

Each type of the shared interface `z2ui5_if_types` now sits on the object whose
signature uses it:

| What you have | What to write |
|---|---|
| `z2ui5_if_types=>ty_s_get` | `z2ui5_if_client=>ty_s_get` — the return type of `get( )` |
| `z2ui5_if_types=>ty_s_event_control` | `z2ui5_if_client=>ty_s_event_control` — the `s_ctrl` of `_event( )` |
| `z2ui5_if_types=>ty_s_name_value` / `ty_t_name_value` | `z2ui5_if_client=>ty_s_name_value` / `ty_t_name_value` |
| `z2ui5_if_types=>cs_device` | `z2ui5_if_client=>cs_device` |
| `z2ui5_if_types=>ty_s_http_context` / `ty_s_http_config` / `ty_s_http_config_post` | the same names on `z2ui5_if_ui5_exit`, whose two methods take them |
| `z2ui5_if_types=>ty_s_draft` | `z2ui5_cl_ui5_srv_draft=>ty_s_draft` |
| `z2ui5_if_types=>ty_s_config` | written out inside `z2ui5_if_client=>ty_s_get-s_config` |

```abap
" old
DATA ls_get TYPE z2ui5_if_types=>ty_s_get.

" new
DATA ls_get TYPE z2ui5_if_client=>ty_s_get.
```

`z2ui5_if_types` still ships, unchanged, from
[abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext), so a declaration that
names it compiles with that repository installed. But four of the types have
changed since, and the frozen copies did not follow:

| Type | What changed on the new one |
|---|---|
| `ty_s_get` | carries `t_model_skipped` |
| `ty_s_event_control` | lost `check_allow_multi_req`, gained further options such as `check_queue_last` |
| `ty_s_http_config` | lost `title` and `custom_js` |
| `ty_s_http_config_post` | gained `check_trust_forwarded_host`, `check_monitor_active` and `draft_keep_per_chain` |

A variable of one of these old types no longer fits the signature:
`ls_get = client->get( )` and `_event( s_ctrl = ls_ctrl )` are both a syntax
error. Declare it with the new name. The other types are identical field for
field; change those when you next touch the class.

### Utility classes

`z2ui5_cl_util`, `z2ui5_cl_util_ext`, `z2ui5_cl_util_db`, `z2ui5_cl_util_http`,
`z2ui5_cl_util_log`, `z2ui5_cl_util_msg`, `z2ui5_cl_util_range`,
`z2ui5_cl_util_xml`, `z2ui5_cx_util_error` and the table `Z2UI5_T_91` moved
unchanged to [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) with
1.149.0.

::: warning Code that still uses them: install abap2UI5-ext
Pull [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) with abapGit next
to abap2UI5 (`main`, on NetWeaver 7.02 - 7.4x its branch `702`) and everything
keeps working as before - the table and its data stay in your system. Without
it, code naming one of these classes no longer activates after the upgrade.
No add-on needs it: each one carries its own copy of what it uses.

From 2026-11-17 to 2026-11-25 all objects of this chapter were in
abap2UI5/frontend instead, which is retired: an installation that pulled them
from there changes the URL of that abapGit repository to
`https://github.com/abap2UI5/abap2UI5-ext` (branch `main`, or `702`) and pulls.
Nothing is deleted; the objects are the same.

There is no public replacement API for app code. For new code, copy what you
need from [`abap-util`](https://github.com/abap-util/technical-api), or call SAP
standard: for base64, `cl_web_http_utility`, or
`cl_http_utility=>if_http_utility~encode_x_base64( )` on older releases. A
failing library raises its own exception instead of being wrapped. For JSON, see
the section below.
:::

### JSON is built and read by hand

**There is deliberately no released JSON parser or writer.** `/ui2/cl_json` is
not released for ABAP Cloud, and `xco_cp_json` is missing on 7.02. The bundled
[ajson](/technical/tools/ajson) is the framework's model engine, a mirrored copy
of an external project; the abap2UI5 linter reports it as `non-released-api`
when an app names it.

**Outbound — a control property that must receive an object.** An example is the
manifest of a `sap.ui.integration` Card: its keys (`sap.app`, `sap.card`) are
not valid ABAP field names, and UI5 reads a *string* manifest as a manifest URL.
Keep the JSON in a `string` attribute, compose it in ABAP, and bind it as a
node:

```abap
client->_bind( val = mv_card_manifest json = abap_true )
```

A string that does not parse raises an exception. The binding is outbound only:
the attribute is not read back. Where the control accepts a URL instead, bind
that; it needs no flag.

**Inbound — an event argument that arrives as JSON.** Write the few lines that
read the field you need. `Z2UI5_CL_SMP_APP_327`
([`json_get_value`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_327.clas.abap),
one field of a flat object) and `Z2UI5_CL_SMP_APP_197`
([`json_get_values`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_197.clas.abap),
one property across an array of objects) are the pattern to copy: find
`"<name>":"` and take what stands up to the next quote.

Two limits of the pattern:

- **It is a reader for FLAT payloads.** A control-valued event parameter is sent
  as an object of the control's `ID` plus its public properties, and a property
  whose value is itself an object or an array travels as one. For a nested
  value, use a two-way bound attribute instead of an event argument: it needs no
  parsing.
- **A payload composed from user input needs escaping on both ends**, for
  example when your app publishes JSON into an AMC channel. A quote the user
  typed reaches the reader as `\"`, and a `substring_before` on the next quote
  ends the value early. `Z2UI5_CL_SMPS_APP_489`
  ([samples-stack](https://github.com/abap2UI5/samples-stack/blob/main/src/07/z2ui5_cl_smps_app_489.clas.abap))
  has a writer that escapes and a reader that resolves the escapes.

For arbitrary, nested JSON the framework has no tool.

## Removed: does not compile any more {#removed}

Every name below is **gone**, from the framework and from abap2UI5-ext alike: a
call that still writes one fails at activation. Work through these entries
before you pull the release that removed them - the table above names it.

### App test harness: `z2ui5_cl_ui5_test` → headless-frontend {#ui5-test}

*Next release* - removed on `main`
([#3185](https://github.com/abap2UI5/abap2UI5/issues/3185)), deprecated with
1.153.0, which is the last release that carries it (it shipped from 1.151.0
on). The core carries no test tooling of its own: driving an app from ABAP
Unit is the job of
[abap2UI5/headless-frontend](https://github.com/abap2UI5/headless-frontend),
installed with abapGit next to abap2UI5 (1.152.0 or later). Its
`z2ui5_cl_frontend_sim` plays the browser's side of the protocol and runs
every roundtrip through the released `z2ui5_cl_ui5_headless`.

```abap
" old
DATA(test) = z2ui5_cl_ui5_test=>start( NEW zcl_my_app( ) ).
test->set_model( path = `/NAME` val = `World` ).
test->event( `POST` ).
DATA(messages) = test->messages( ).
cl_abap_unit_assert=>assert_equals( exp = `Hello World`
                                    act = messages[ 1 ]-text ).

" new
DATA(sim) = z2ui5_cl_frontend_sim=>start_instance( NEW zcl_my_app( ) ).
sim->set_value( name = `NAME` value = `World` ).
sim->click( `POST` ).
DATA(messages) = sim->get_messages( ).
cl_abap_unit_assert=>assert_equals( exp = `Hello World`
                                    act = messages[ 1 ]-text ).
```

| `z2ui5_cl_ui5_test` | `z2ui5_cl_frontend_sim` |
|---|---|
| `start( NEW zcl_app( ) )` | `start_instance( NEW zcl_app( ) )`, or `start( )` with the class name |
| `set_model( path = … val = … )` | `set_value( name = … value = … )`; `set_json( )`, `set_bool( )`, `set_cell( )` and `set_row( )` for a value that is not text |
| `event( )` | `click( )` |
| `view_xml( )`, `popup_xml( )`, `popover_xml( )`, `nest_xml( )` | `get_view( )` (optionally with a `layer`), `get_popup( )`, `get_popover( )`, `get_layers( )` |
| `model( )` | `get_model( )`, `get_value( )` |
| `messages( )`, `actions( )` | `get_messages( )`, `get_actions( )` |
| `restore( )` | `resume( )` with the draft id, the state and `refresh` |
| `app( )` | `get_app_instance( )`; `get_app( )` answers the class name |
| `start_called( NEW zcl_app( ) )` | `start_called( NEW zcl_app( ) )` - the app is the target of a `nav_app_call( )` |
| `nav_called( )`, `nav_left( )` | `get_nav_called( )`, `get_nav_left( )` |
| `timer( )`, `timer_event( )` | `tick( )`, `get_timer( )-event` |
| `leave( )` | `leave( )` |

Two differences to watch while moving a test over. `set_model( )` and
`model( )` take a binding path with table rows counted from 0
(`/MT_TAB/0/NAME`); `get_value( )` counts rows from 1, as `set_cell( )`
does (`MT_TAB/1/NAME`). And `z2ui5_cl_ui5_test` kept its drafts in memory,
while the simulator's roundtrips write them into the draft table, as a browser
session does - a test class that drives it says `RISK LEVEL DANGEROUS`.

One answer differs: `get_nav_left( )` after an app left back to an app of
the test's own (not one started with `start_called( )`) returns the app that
left as it answered its previous roundtrip, so a change its `main( )` made
right before `nav_app_leave( )` is missing for a draft-based app. A test that
reads exactly that has no counterpart yet: start the leaving app with
`start_called( )` where the test allows it, or keep the installation on
1.153.0 until the simulator answers it.

### `z2ui5.cc.ExcelBridge` and `z2ui5.cc.NativeBridgeScan` → custom-controls {#bridge-controls}

*Next release* - removed on `main`
([#3201](https://github.com/abap2UI5/abap2UI5/issues/3201)), deprecated with
1.153.0, which still serves both. Each of the two works only next to one
addon - `ExcelBridge` in the
task pane of [embed-excel](https://github.com/abap2UI5-addons/embed-excel),
`NativeBridgeScan` in the shell of
[embed-mobile](https://github.com/abap2UI5-addons/embed-mobile) - and the core
carries no control that needs a particular addon.
[abap2UI5-addons/custom-controls](https://github.com/abap2UI5-addons/custom-controls)
takes both over under its namespace `z2ui5_cci.cc`, with the same properties
and events and the same behavior outside the add-in or the shell (an
invisible placeholder). The core serves them from the addon's classes
(`?z2ui5-bundle=cci`), so no BSP is needed.

Install custom-controls with abapGit next to abap2UI5 and change the
namespace:

```xml
<!-- old -->
<mvc:View xmlns="sap.m" xmlns:mvc="sap.ui.core.mvc" xmlns:z2ui5="z2ui5.cc">
    <z2ui5:ExcelBridge id="excel" rows="{/MT_ROWS}"/>
    <z2ui5:NativeBridgeScan value="{/MV_CODE}"/>
</mvc:View>

<!-- new -->
<mvc:View xmlns="sap.m" xmlns:mvc="sap.ui.core.mvc" xmlns:cci="z2ui5_cci.cc">
    <cci:ExcelBridge id="excel" rows="{/MT_ROWS}"/>
    <cci:NativeBridgeScan value="{/MV_CODE}"/>
</mvc:View>
```

With the view builder the same two changes are the `xmlns:` attribute on the
root, ``a( n = `xmlns:cci` v = `z2ui5_cci.cc` )``, and the `ns` of the
control, ``ns = `cci` ``. Nothing else in the view or the app changes.

### The outbound HTTP client of `z2ui5_cl_ui5_util_http` {#http-client}

*Next release* - removed on `main`
([#3202](https://github.com/abap2UI5/abap2UI5/issues/3202)), deprecated with
1.153.0, which still has them. `client_create( )`, `client_call( )` and
`client_request( )`, with their helpers, were the outbound half of the class.
The framework never sends an outbound request itself; the methods came in for
the language model providers, which left the core with 1.151.0. The class is
not released API (it is in `src/00`, not `src/02`), but its comment offered
these methods to app code, so they went through a deprecation release.

What to call instead:

- A client of your own: `cl_http_client` on Standard ABAP,
  `cl_web_http_client_manager` on ABAP Cloud.
- Or the same methods with the same signatures from
  [abap-util](https://github.com/abap-util/technical-api)
  (`zabaputil_cl_util_util_http`, the original this class is copied from) or
  from [ui-toolkit](https://github.com/abap2UI5-addons/ui-toolkit)
  (`z2ui5_cl_utk_util_http`).

```abap
" old
DATA(response) = z2ui5_cl_ui5_util_http=>client_call( method = `GET`
                                                     url    = lv_url ).

" new - the same call from ui-toolkit
DATA(response) = z2ui5_cl_utk_util_http=>client_call( method = `GET`
                                                     url    = lv_url ).
```

The server half of the class stays: `factory( )`, `factory_cloud( )`,
`get_req_info( )`, `get_header_field( )`, `set_cdata( )`,
`set_header_field( )`, `set_status( )`, the cookies and
`set_session_stateful( )` - the connector addons use it.

### Windowed tables → paging in the app {#windowed-tables}

Removed with 1.153.0, without a deprecation release. `window_bind_tab( )`
(1.149.0 to 1.152.0) bound the rows an app had loaded and let the list binding
ask the app for more, or for a new sort or filter.

Bind the rows on screen with `_bind( )` and read the next page on an event of
your own - [Paging in the App](../cookbook/model/tables#paging-in-the-app) shows
the pattern. Move the code for `MORE` to the event of a *More* button, and the
code for `SORT` and `FILTER` to the events of your sort and search controls. The
native *More [50 / 5000]* trigger of a growing list and the scroll bar over all
rows of a `sap.ui.table.Table` have no replacement: the browser holds only the
rows it shows.

### The model-update methods do nothing

`view_model_update( )`, `nest_view_model_update( )`,
`nest2_view_model_update( )`, `popup_model_update( )` and
`popover_model_update( )` were **empty methods**. 1.151.0 removed
them - a call no longer compiles.

The framework compares the model before and after `main( )` and sends it to
every open view slot when it changed. An unchanged model sends nothing.

```abap
" old
METHOD z2ui5_if_app~main.
  CASE client->get( )-event.
    WHEN `BUTTON_POST`.
      ms_data-status = `posted`.
      client->view_model_update( ).      " <-- delete this
  ENDCASE.
ENDMETHOD.

" new
METHOD z2ui5_if_app~main.
  CASE client->get( )-event.
    WHEN `BUTTON_POST`.
      ms_data-status = `posted`.
  ENDCASE.
ENDMETHOD.
```

Delete the calls. `npx @abap2ui5/linter src --fix` removes them for you.

::: warning One case genuinely changed
An **unchanged** model can no longer be forced back onto the client, for example
to reset a control that wrote a bound property without sending it back. Rebuild
the view with `view_display( )` for that.
:::

### `_bind_edit( )` → `_bind( )` {#bind-edit}

There is only **one** binding, `_bind( )`. `_bind_edit( )` was an alias of it
with identical behavior. 1.151.0 removed it - a call no longer compiles.

```abap
" old
value = client->_bind_edit( ms_data-name )

" new
value = client->_bind( ms_data-name )
```

`custom_mapper_back` / `custom_filter_back` went with it; they had no effect any
more. Drop the arguments together with the rename: that is the one `_bind_edit`
case `--fix` reports instead of rewriting.

See [Data Binding](/cookbook/model/binding) for the full picture.

### `_event_client( )` → `follow_up_action( )` {#event-client}

Removed with 1.152.0. Deprecated since
1.143.0 ([#2715](https://github.com/abap2UI5/abap2UI5/issues/2715)).

`follow_up_action( )` is the same call in the same position.

```abap
" old
)->a( n = `press` v = client->_event_client( val = client->cs_event-popup_close ) )

" new
)->a( n = `press` v = client->follow_up_action( val = client->cs_event-popup_close ) )
```

The arguments stay as they are, and `--fix` does the rename. A class of your own
that implements `z2ui5_if_client` (a wrapper around the client) drops its
`_event_client` method.

### `custom_mapper` / `custom_filter` on `_bind( )` {#bind-custom-mapper-filter}

Removed with 1.152.0. Both parameters handed your app a reference into the
bundled AJSON library, a mirrored copy of an external project and not a contract
abap2UI5 owns. A call that still passes either one does not compile.
`custom_mapper_back` / `custom_filter_back` on `_bind_edit( )` went earlier,
[with that method](#bind-edit).

`_bind( )` has a declarative replacement for each use, explained in
[JSON and the Shape of the Model](/cookbook/model/binding#json-and-the-shape-of-the-model):

| What you used AJSON for | What to write instead | Sample |
|---|---|---|
| Drop initial fields so the UI5 default applies (`create_empty_filter`) | `omit_initial`, or `omit_initial_paths` for single columns | [`Z2UI5_CL_SMP_APP_507`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_507.clas.abap) |
| Get a model **node** instead of a quoted string — under keys no ABAP component could be named after | `json = abap_true` | [`Z2UI5_CL_SMP_APP_509`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_509.clas.abap) |
| Anything else | Shape the value in ABAP before you bind it | — |

```abap
" old - a filter that drops initial fields
client->_bind( val = ms_data custom_filter = NEW lcl_skip_initial( ) )

" new
client->_bind( val = ms_data omit_initial = abap_true )

" or scoped to the fields that need it - an abap_false that MUST reach the
" client is itself initial, so list the numeric/enum columns and leave booleans
client->_bind( val                = ms_data
               omit_initial_paths = VALUE #( ( `PRICE` ) ( `STATE` ) ) )
```

```abap
" old - a mapper, so the model carries keys an ABAP structure cannot spell
client->_bind( val = ms_card custom_mapper = lo_manifest_mapper )

" new - the string already holds the JSON, so splice it in as a node
client->_bind( val = mv_card_manifest json = abap_true )
```

#### Little to migrate, in practice

Update the add-ons sql-console, rap-ext and custom-controls together with
abap2UI5: they used the parameters and were migrated. custom-controls deleted
`z2ui5_cl_cci_json_filter`, the empty-value filter apps used to pass; write
`omit_initial` instead. The [linter](https://github.com/abap2UI5/linter) reports
every call that still passes one, or
`grep -ri "custom_mapper\|custom_filter" src` finds them.

#### One gap, and one thing that stays

`_bind( )` cannot map differently **per direction**. That only ever lived on
`_bind_edit( )`, whose `_back` halves had stopped being evaluated long before
the method was removed.

AJSON itself stays as the model engine behind every roundtrip; only the two
parameters are gone.

A session that was open while the system was updated cannot be restored once:
its stored state still carries the mapper slot. The user sees the error page a
single time, and the next start is a fresh app.

### `z2ui5_if_exit` → `z2ui5_if_ui5_exit`

Only the name of the user-exit interface changed. The two methods, the three
types and the behavior are the same.

```abap
" old
CLASS zcl_a2ui5_user_exit DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_exit.
ENDCLASS.

" new
CLASS zcl_a2ui5_user_exit DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_ui5_exit.
ENDCLASS.
```

**`z2ui5_if_exit` is deleted with 1.151.0**, and abap2UI5 no longer looks it up.
An exit class that still implements it does not compile, and the installation
runs on the shipped defaults - no custom Content-Security-Policy, theme or
bootstrap. Before you upgrade, replace the interface and rename the two methods
to `z2ui5_if_ui5_exit~set_config_http_get` and `~set_config_http_post` -
parameters and types are the same. The new name exists since 1.144.0.

### The `view` parameter of `_bind( )` / `_bind_edit( )`

**Removed.** One model serves every open view slot, so the parameter had nothing
to select and had no effect. Delete it; a call that still names it does not
compile.

```abap
" old
client->_bind( val = ms_data view = client->cs_view-popup )

" new
client->_bind( ms_data )
```

`cs_view` itself stays: it is the view slot of `follow_up_action( )`.

### The view slot of a control call

The view slot of a `cs_event-control_by_id` call was the **second** entry of
`t_arg` — `id`, `view`, `method`, `params`. It is the `view` parameter of
`follow_up_action( )` now (default `cs_view-main`, which resolves the id across
all open views):

```abap
" old - the slot as a positional argument
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `NavCon` ) ( `POPUP` ) ( `to` ) ( `page2` ) ) ).

" new - the slot is the view parameter
client->follow_up_action( val   = client->cs_event-control_by_id
                          view  = client->cs_view-popup
                          t_arg = VALUE #( ( `NavCon` ) ( `to` ) ( `page2` ) ) ).
```

**Removed.** A call that still passes `` `MAIN` `` as the second entry shifts
every argument by one — the slot name becomes the method — and fails on the
frontend. Drop the entry and pass the slot as `view`; see
[Frontend Actions](/cookbook/event_navigation/frontend#the-view-parameter).

### `cs_event-wizard_set_next_step`

**Removed.** The event bundled two calls on a Wizard, `discardProgress( oStep )`
and `oStep.setNextStep( oNext )`. Write them as two `control_by_id` calls;
`goToStep` is available the same way.

```abap
" old
client->follow_up_action( val   = client->cs_event-wizard_set_next_step
                          t_arg = VALUE #( ( `wizard` ) ( `step2` ) ) ).

" new
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `wizard` ) ( `discardProgress` ) ( `step1` ) ) ).
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `step1` ) ( `setNextStep` ) ( `step2` ) ) ).
```

A call that still names the constant does not compile, and the raw string
`WIZARD_SET_NEXT_STEP` does nothing.

### The `nav_container_to` event family

`cs_event-nav_container_to` and its `nest_` / `nest2_` / `popup_` / `popover_`
variants are **gone**; an app that names one fails at compile time. Write
`cs_event-control_by_id` with method `to`, which is what the backend turned them
into. The same call reaches every *other* method of a NavContainer:

```abap
" old
client->follow_up_action( val   = client->cs_event-nav_container_to
                          t_arg = VALUE #( ( `navcon` ) ( `page2` ) ) ).

" new
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `navcon` ) ( `to` ) ( `page2` ) ) ).
```

A container in another view slot took a variant of its own; now it is the
`view` parameter:

```abap
" old: cs_event-popup_nav_container_to
" new
client->follow_up_action( val   = client->cs_event-control_by_id
                          view  = client->cs_view-popup
                          t_arg = VALUE #( ( `navcon` ) ( `to` ) ( `page2` ) ) ).
```

One difference for the MAIN variant: `cs_view-main` resolves the id across every
open view, where the removed constant looked in the main view only. It matters
only for an id that exists in two open slots at once.

### `cs_config-title` → `cs_event-set_title`

The page title is set by the app, at any point while it runs, and no longer in
the user exit:

```abap
" old - in your z2ui5_if_exit implementation
METHOD z2ui5_if_exit~set_config_http_get.

    cs_config-title = `Invoice App`.

ENDMETHOD.

" new - in your app, whenever the title should change
client->follow_up_action( val   = client->cs_event-set_title
                          t_arg = VALUE #( ( `Invoice App` ) ) ).
```

The field was removed from `cs_config` in 1.145.0, so an exit that still assigns
it no longer compiles — delete the line. While UI5 boots, the tab shows the
constant title `abap2UI5`. Inside a Fiori Launchpad shell `cs_event-set_title`
titles the shell as well, from 1.151.0 on; `cs_event-set_title_launchpad` is the
variant that sets the shell title only. See
[Title](/cookbook/browser_interaction/title).

### The URL API is `hash_*` and `app_state_*` now

<Badge type="tip" text="1.144.1" />

One naming rule covers everything that touches the URL: `nav_*` is navigation
between apps, `hash_*` is the URL fragment (named after
`sap/ui/core/routing/HashChanger`), and `app_state_*` is the state the URL
carries.

| What you have | What to write | Why the name changed |
|---|---|---|
| `client->set_push_state( )` | `client->hash_set( )` | `HashChanger#setHash`. "Push state" described the old `history.pushState` implementation, which the HashChanger-backed write replaced |
| `client->set_app_state_active( )` | `client->app_state_set_active( )` | the family prefix, so it sorts next to `app_state_get_href( )` |
| `cs_event-set_nav_routing` | `cs_event-hash_routing` | it is the *hash* that is being routed; `nav_*` is app-to-app navigation |
| `cs_event-clipboard_app_state` | `app_state_get_href( )` + `cs_event-clipboard_copy` | the backend composes the link now, so the app can show or mail it, not only copy it |

The first two also had an *event* spelling — `cs_event-set_push_state` and
`cs_event-set_app_state_active`, alias constants for `cs_event-hash_set` and
`cs_event-app_state_set_active`. They are removed with the methods.

**Removed.** Every name but the last is a pure rename. A call that still writes
an old one does not compile:

```abap
" before
client->set_push_state( `&my-app-state=detail` ).
client->follow_up_action( client->cs_event-set_nav_routing ).

" after
client->hash_set( `&my-app-state=detail` ).
client->follow_up_action( client->cs_event-hash_routing ).
```

`cs_event-clipboard_app_state` composed the link in the browser and could only
put it on the clipboard. Its replacement hands the string to the backend, so an
app can show it in an `Input`, mail it or render it as a QR code. The link also
keeps a Fiori Launchpad's shell hash, so a recipient lands in the app instead of
on the launchpad home page:

```abap
" before - fire and forget, the link never existed in ABAP
client->follow_up_action( client->cs_event-clipboard_app_state ).

" after - the app owns the string
share_link = client->app_state_get_href( ).
client->follow_up_action( val   = client->cs_event-clipboard_copy
                          t_arg = VALUE #( ( share_link ) ) ).
```

One behavior changed with 1.151.0. Until then `hash_set( )` *appended* its value
to the hash the page already had (`&my-app-state=detail`) for an app without a
`cs_event-hash_attach_changed` listener. Now the value is always the whole app
hash, and `hash_set( )` / `hash_replace( )` write only for an app that has
registered the listener. Without one, and under `cs_event-hash_routing`, nothing
is written and the frontend says so in its log. An app that relied on the suffix
registers the listener and writes a whole hash (`/detail`); see
[URL Hash and Routing](/cookbook/event_navigation/navigation/hash#stepping-back).

`hash_replace( )`, `cs_event-hash_back` and `cs_event-hash_attach_changed` are
new, not renamed: see
[URL Hash and Routing](/cookbook/event_navigation/navigation/hash).

### `check_allow_multi_req` → `check_queue_last`

`s_ctrl-check_allow_multi_req` sent the event while another roundtrip was still
running, so the responses could land in any order. It was used for an event that
fires per keystroke: `liveChange`, `liveSearch`, `sliderChange`. Use
`check_queue_last` there: while a roundtrip is in flight, the **last** event
fired is kept and sent once the response has landed. The order is preserved, and
the backend ends on the control's current value.

```abap
" old - one round-trip per keystroke, responses in any order
)->a( n = `liveChange` v = client->_event(
    val    = `SEARCH`
    s_ctrl = VALUE #( check_allow_multi_req = abap_true ) )

" new - one round-trip at a time, the last keystroke survives
)->a( n = `liveChange` v = client->_event(
    val    = `SEARCH`
    s_ctrl = VALUE #( check_queue_last = abap_true ) )
```

The component is gone from `ty_s_event_control`, so an app that names it does
not activate — the rename above is the whole migration. Without the flag, every
event fired during a roundtrip is dropped. The exception is a timer tick: from
1.151.0 on a click that meets one is held back and sent after it.

### The UI5 options of `message_toast_display( )` / `message_box_display( )`

**Removed.** These parameters were plain `sap.m` options abap2UI5 only passed
on. They are set on the control now.

| Method | Parameters gone |
|---|---|
| `message_toast_display( )` | `width`, `my`, `at`, `of`, `offset`, `collision`, `autoclose`, `animationtimingfunction`, `animationduration`, `closeonbrowsernavigation`, `class` |
| `message_box_display( )` | `textdirection`, `closeonnavigation`, `dependenton`, `contentwidth` |

A call that still passes one of them fails on the parameter, not on the method.
What stays:

- `message_box_display( )`: `text`, `type`, `title`, `styleclass`, `actions`,
  `emphasizedaction`, `initialfocus`, `details`, `onclose` and `icon`. `icon`
  was removed with the others in 1.144.1 and is a parameter again from 1.151.0
  on.
- `message_toast_display( )`: `text`, `duration` and `onclose`.

The replacement is the whitelisted global call, whose last argument is the
option object of `sap.m.MessageToast.show( )` / `sap.m.MessageBox.<type>( )`
1:1 — an argument that starts with a brace travels as real JSON:

```abap
" old
client->message_box_display( text         = `Not saved.`
                             type         = `error`
                             contentwidth = `30rem` ).

" new - the display method IS the box type
client->follow_up_action(
    val   = client->cs_event-control_global
    t_arg = VALUE #( ( `MESSAGE_BOX` )
                     ( `error` )
                     ( `Not saved.` )
                     ( `{"contentWidth":"30rem"}` ) ) ).
```

The options behave identically on both paths: `onClose` stays a backend event
name, the details are still expanded, `dependentOn` is still resolved to a
control. Wired into a view, the raw path needs no roundtrip. See
[Message](/cookbook/translation_messages/message).

### The `z2ui5` frontend global

**Removed.** The global object `window.z2ui5`, which apps could reach from
custom JavaScript, is gone, and so is everything that existed only to reach it.

`cs_event-z2ui5` called a function you had registered as a `z2ui5.*` member. The
raw expression form of `follow_up_action( )` went as well. What the function did
belongs in a [custom control](/advanced/extensibility/custom_control) in the
customer frontend BSP (`z2ui5_ccc`), reached like any other control:

```abap
" old
client->follow_up_action( val   = client->cs_event-z2ui5
                          t_arg = VALUE #( ( `myFunction` ) ) ).

" new - the function is a method of a custom control in the view
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `myControl` ) ( `myFunction` ) ) ).
```

The UI5 globals need no control of their own: `cs_event-control_global`
reaches `MessageToast`, `MessageBox`, `BusyIndicator` and the rest - see
[Frontend Actions](/cookbook/event_navigation/frontend#calling-control-methods-on-the-frontend).

`z2ui5_cl_pop_js_loader`, the built-in popup that loaded such a function onto
the global, is removed with it.

The `z2ui5.Util` and `z2ui5.Formatter` globals, and the `z2ui5/Util` module,
are gone too. The date helpers live in `z2ui5/model/formatter`, loaded on the
view root with `core:require` (on every UI5 release abap2UI5 supports, 1.71
included):

```abap
" old
|\{ path: '{ client->_bind( val = mv_date path = abap_true ) }', formatter: 'z2ui5.Util.DateCreateObject' \}|

" new - view->a( n = `core:require` v = `{Formatter: 'z2ui5/model/formatter'}` )
|\{ path: '{ client->_bind( val = mv_date path = abap_true ) }', formatter: 'Formatter.DateCreateObject' \}|
```

See [Formatter](/cookbook/model/formatter).

### Invisible custom controls

Each invisible helper control is a call from ABAP now, with no control in the
view:

| Control | Replacement |
|---|---|
| `Timer` | `client->timer_set( )` / `timer_stop( )` for a timer that repeats (1.151.0), `cs_event-start_timer` for a single shot — [Timer](/cookbook/browser_interaction/timer) |
| `Focus` | `cs_event-set_focus` — [Focus](/cookbook/browser_interaction/focus) |
| `Scrolling` | `cs_event-scroll_to` / `scroll_into_view` — [Scrolling](/cookbook/browser_interaction/scrolling) |
| `Title` | `cs_event-set_title` — [Title](/cookbook/browser_interaction/title) |
| `LPTitle` | `cs_event-set_title`, which titles the launchpad shell as well from 1.151.0 on; `cs_event-set_title_launchpad` for the shell alone — [Title](/cookbook/browser_interaction/title) |
| `Favicon` | `cs_event-set_favicon` |
| `Info` | `client->get( )-s_device` / `-s_ui5` / `-s_focus` / `-s_scroll` — [Frontend Info](/cookbook/device_capabilities/info) |
| `History` | `client->hash_set( )` — [URL Handling](/cookbook/browser_interaction/url_handling) |

Drop the control from the view and make the call in your event handler:

```abap
" old - an invisible control in the view carried the title
view->_generic( name = `Title` ns = `z2ui5` )->_cc_plain_xml( `Invoice 4711` ).

" new - no control, one call
client->follow_up_action( val   = client->cs_event-set_title
                          t_arg = VALUE #( ( `Invoice 4711` ) ) ).
```

The eight controls are **removed** with 1.149.0: a view that still names one
fails to load. See [Frontend Actions](/cookbook/event_navigation/frontend) for the full
argument list of each event.

Migrating a `Timer` whose `finished` wire kept the busy indicator down with
`s_ctrl-check_no_busy`: `cs_event-start_timer` takes the same flag as its third
argument, `` `X` `` (1.146.0) — see
[Timer](/cookbook/browser_interaction/timer#without-the-busy-indicator).
