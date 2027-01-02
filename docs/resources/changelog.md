---
outline: [2, 4]
description: The abap2UI5 release notes - every release with its changes, newest first.
---
# Release Notes

See [Deprecations](/resources/deprecations) for what is superseded but still
shipping, and for the full removal list with migration notes.

## 1.153.0
2026-12-21
- Releases: every release is three tags - `X.Y.Z`, `X.Y.Z-702` for 7.02 to 7.4x and, new, `X.Y.Z-cloud` for ABAP Cloud ([Quickstart](/get_started/quickstart#_1-install-the-framework-via-abapgit))
- Content density: `follow_up_action( val = client->cs_event-set_content_density t_arg = VALUE #( ( `cozy` ) ) )` switches the page between compact and cozy, the touch size a handheld scanner needs
- `z2ui5_if_ui5_monitor`: the roundtrip carries the request and response bodies (`body_request`, `body_response`), so a recorder needs no line in the HTTP handler
- `check_hide_error_details` of the user exit reaches the frontend: the error dialog shows one plain sentence with Retry and Restart, and the developer tools stay closed. Where a Retry is offered it is the primary action of the dialog
- Routing: the app state is KEEP routing - the URL of `app_state_set_active( )` is `#/app/<CLASS>/<DRAFT>`; a link of the former format starts the app fresh
- Embedding: an app embedded without `ownsPage` no longer sends the host page's URL; a renamed installation gets a UI5 namespace of its own
- Performance: a bound `SORTED` or `HASHED` table of flat rows is serialized directly, model roundtrips scan less, bulk table edits, clipboard copies and restored filters need less JavaScript, and every page loads about 17 KB less
- Binding: row edits of a bound `SORTED` table keep the order, invalid dates and times and texts longer than their field are refused and listed in `t_model_skipped`, values behind a bound reference reach the browser; apps with a typed data reference run on a system again
- Roundtrip and frontend: a stateful session survives `nav_app_call( )`, a roundtrip that fails after switching to stateful is rolled back; fixes for `FileUploader`, message boxes, keyboard shortcuts, Ctrl+C on tables without bound items and a click during a view rebuild
- `@abap2ui5/node-runtime`: `registerClass( )` and `outside( )` for hosts

**Deprecated** - still shipped, removed in a later release ([Deprecations](/resources/deprecations))
- `z2ui5_cl_ui5_test` - use `z2ui5_cl_frontend_sim` of [headless-frontend](https://github.com/abap2UI5/headless-frontend)
- `z2ui5.cc.ExcelBridge` and `z2ui5.cc.NativeBridgeScan` - use `z2ui5_cci.cc.*` of [custom-controls](https://github.com/abap2UI5-addons/custom-controls)
- the outbound HTTP client of `z2ui5_cl_ui5_util_http` - use a client of your own

**Removed**
- BREAKING: windowed tables - `window_bind_tab( )` and its types are gone; bind the rows on screen with `_bind( )` and page in the app ([Paging in the App](/cookbook/model/tables#paging-in-the-app))

## 1.152.0
2026-12-01
- `z2ui5_cl_ui5_headless`: one roundtrip without HTTP - `request( )` takes the JSON the frontend sends and answers the response JSON; an instance keeps a stateful app like a browser tab
- Every global class of `src/01` and `src/02` is open: none is `FINAL`, and what was `PRIVATE` is `PROTECTED`, so an installation can subclass any class
- Binding: a bound `SORTED` or `HASHED` table takes the row edits of the browser (a key edited into a duplicate is refused and traced); numbers with more digits than a double keeps (`int8`, `decfloat`, long packed, `TZNTSTMPL`) go out as text and are no longer rounded; a `NUMC` takes digits only; a `READ-ONLY` attribute is no longer written from the browser
- Navigation and sessions: `set_session_stateful( abap_false )` from a called app takes effect, `check_on_init( )` is false after `nav_app_call( me )`, and a request whose draft is gone answers 410 with "Session expired - restart the app" instead of an exception dump
- `message_box_display( )` with the default type `information` shows UI5's information box with its icon and translated title
- Frontend: events of the caller's views no longer land in a popup app's draft, nothing is sent behind a fatal error until Retry or Restart, and no Retry is offered after a 504 or a timeout (the backend may have run the event)
- Custom controls, developer tools and the embedded page: many fixes - events that arrive during a roundtrip wait for it instead of being dropped, `FileUploader` fires `typeMissmatch`, the developer tools mask secrets in every export
- Security: `DOWNLOAD_B64_FILE` refuses active file types, every response carries `X-Content-Type-Options: nosniff`, an app start accepts global class names only, and `@abap2ui5/node-runtime` binds `127.0.0.1` unless a host is given
- The vendored ajson and S-RTTI carry framework names (`z2ui5_cl_ui5_ajs`, ...); the model service is split into four classes
- 7.02: the frontend classes and the test include of the model service activate on 7.02 again

**Removed**
- BREAKING: `_bind( )` lost `custom_mapper` and `custom_filter` - use `omit_initial` / `omit_initial_paths`
- BREAKING: `z2ui5_if_client~_event_client( )` (use `follow_up_action( )`), the controller methods `destroyPopup`, `destroyPopover`, `destroyNestView`, `destroyNestView2` and `destroyView`, and the language model seam (`z2ui5_if_ui5_llm`, `z2ui5_cl_ui5_llm` and its providers) - the [linter](/advanced/linter) reports removed names as `removed-api`
- BREAKING: `z2ui5_cl_ui5_util_context` lost the 22 symbols it kept for the legacy classes of abap2UI5-ext - update abap2UI5-ext with abap2UI5
- `z2ui5_cl_ui5_http_handler` is `CREATE PROTECTED`, and `get_request( )` is gone

## 1.151.0
2026-11-25

What to do when you update, step by step: [What Changed in November 2026](/resources/whats_new_2026_11).
- One pull is a running installation: the ICF node `/sap/bc/z2ui5`, its handler `z2ui5_cl_ui5_icf_handler` (was `z2ui5_cl_lp_handler`) and the BSP `Z2UI5` for the launchpad are part of abap2UI5 (package `src/03`). Node and BSP keep their names. [abap2UI5/frontend](https://github.com/abap2UI5/frontend) is retired - remove it from abapGit without deleting its objects, then pull abap2UI5
- ABAP Cloud: the branch `cloud`, generated from `main`, carries the HTTP service, its handler, the IAM objects and the app as a Fiori project in `app/`
- Navigation: `check_on_nav_back( )`, `nav_app_call( tag = ... )` with `get_nav_tag( )`, `check_nav_pending( )` and `keep_messages` on `nav_app_leave( )` / `nav_app_call( )`
- Timers: `timer_set( )` and `timer_stop( )` declare a timer per app that the framework arms whenever the app gets the screen; `START_TIMER` repeats, the new event `STOP_TIMER` ends it, a tick that changes nothing writes no draft, and a click during a tick is no longer dropped
- Launchpad: `set_title` titles the shell as well, `get_start_param( )` reads a start parameter however the app was started
- `message_box_display( icon = ... )`: the icon of the box is a parameter again
- Drafts: smaller (only the needed rows, no type descriptors) and pruned per chain with the user exit field `draft_keep_per_chain` (2 by default)
- `z2ui5_cl_ui5_test`: a public test harness that drives an app from ABAP Unit through the real framework, one roundtrip per call
- Binding: attributes an interface declares and fields with a namespace (`/ABC/FIELD`) bind; `z2ui5_cl_ui5_view_builder=>component_path( )` returns the relative path of such a column
- Speed: the frontend is a cached, smaller bundle and loads while UI5 boots - the first view is on screen about 0.5 s earlier; the custom controls load only when a view uses one
- Wire protocol 3 (VIEWS / NAV / ACTIONS, `S_FRONT.ROUTE`, event flags as one object) - apps change nothing

**Removed**
- BREAKING: `z2ui5_cl_xml_view`, `z2ui5_cl_xml_view_cc`, `z2ui5_if_types` and the `z2ui5_cl_pop_*` popups left the core; with the utilities they ship from [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext). An installation that took them from abap2UI5/frontend changes that abapGit repository's URL to abap2UI5-ext and pulls
- BREAKING: `z2ui5_cl_http_handler` (use `z2ui5_cl_ui5_http_handler`) and the former exit interface `z2ui5_if_exit` (implement `z2ui5_if_ui5_exit`)
- BREAKING: `_bind_edit( )` and the five `*_model_update( )` methods - the [linter](/advanced/linter) fixes both with `--fix`
- BREAKING: windowed tables are app-driven - `t_sort`, `t_filter` and `window_get_row( )` are gone
- BREAKING: the offline queue (experimental); `hash_set( )` / `hash_replace( )` write only for an app with a hash listener; an own draft store implements `prune_chain( )` and `touch( )`

## 1.150.0
2026-11-20
- Drafts: a draft row with a blank owner - one written before the `UNAME` column - is no longer read, found, counted or overwritten as anyone's. 1.149.x tolerated such rows for the upgrade window; that tolerance is gone, as planned
- Repositories moved and renamed: the embed control is [`abap2UI5-addons/embed-ui5-control`](https://github.com/abap2UI5-addons/embed-ui5-control), the mobile shell [`abap2UI5-addons/embed-mobile`](https://github.com/abap2UI5-addons/embed-mobile), the web component frontend [`abap2UI5-addons/embed-webcomponent`](https://github.com/abap2UI5-addons/embed-webcomponent), the Excel add-in [`abap2UI5-addons/embed-excel`](https://github.com/abap2UI5-addons/embed-excel), the playground [`abap2UI5/browser-playground`](https://github.com/abap2UI5/browser-playground) and the legacy utilities [`abap2UI5/abap2UI5-obsolet`](https://github.com/abap2UI5/abap2UI5-ext)
- `window_bind_tab( )` on a table behind a data reference: an edit in the browser - a checkbox, a cell, the selection of a `TableSelectDialog` - now reaches the app. The frontend sent the whole node instead of the delta of its rows, and the backend never writes a windowed table back whole, so the edit was dropped
- RTTI helpers of `z2ui5_cl_ui5_util_context`: an initial reference no longer ends the request in the runtime error `REFERENCE_IS_INITIAL`. `rtti_get_typedescr_by_data_ref`, `rtti_get_t_attri_by_oref` and `rtti_get_t_attri_by_any` raise `z2ui5_cx_ui5_util_error` with `RTTI_REFERENCE_IS_INITIAL`; `rtti_check_table_standard` and `rtti_get_flat_components` answer false or empty
- `@abap2ui5/node-runtime`: `abap2ui5-own-apps` keeps the host's DDIC that the transpiler writes into `output/project/_ddic.mjs` and loads it before the host's classes. 1.149.0 refused every host with a table or data element of its own

## 1.149.0
2026-11-16
- Windowed tables: `client->window_bind_tab( val = mt_rows window = 100 )` binds a large table and sends it to the browser `window` rows at a time. The list binding of a growing `sap.m.Table` / `sap.m.List` or of a `sap.ui.table.Table` asks the framework for the next window as it grows or scrolls, in a roundtrip that does not call `main( )`. Sorting and filtering the binding - the column menu of `sap.ui.table`, a `cs_event-binding_call` sort or filter - run on the server over all rows, and an edit or a selection lands in the row of the table it was made in. The app sets an order and a filter of its own with `t_sort` / `t_filter`; `t_filter` and the filter of the binding apply together (AND), the sort is the last one set. `/__WINDOW/<path>/TOTAL` counts the rows the filter lets through
- `client->window_get_row( val = mt_rows row = n )` answers the row of the table behind a position the browser shows - the index in a binding path an event hands over is a position in the server's sort and filter order, not a row of the table
- Windowed tables in the draft: the table is kept next to the app instead of inside its serialization, and while its rows stay the same it is not serialized again. A roundtrip that leaves a table of 10,000 rows as it is (an event, scrolling, a server-side sort or filter) went from 650 ms to 70-80 ms on the Node host. Every draft still holds all rows, so Back/Forward, bookmarks and the draft expiry behave as before; a table behind a data reference is serialized on every roundtrip
- `_bind( )`: `val` and `tab` take a data reference as well - `REF #( mt_rows )`, or an attribute `TYPE REF TO data` holding a table typed at runtime - bound as what it points to, so such a table needs no `ASSIGN` to be bound. A reference that points nowhere raises `BINDING_ERROR`
- Frontend delivery - **breaking for a system that pulls the frontend onto an older backend**: the ICF handler `z2ui5_cl_lp_handler` of every [abap2UI5/frontend](https://github.com/abap2UI5/frontend) branch (`standard`, `cloud`, `_v2`, `_new`) calls `z2ui5_cl_ui5_http_handler` instead of the frozen `z2ui5_cl_http_handler`, so pulling the frontend needs a backend from 1.148.0 on. `z2ui5_cl_http_handler` stays for ICF nodes that name it
- Drafts across the upgrade: a draft written by 1.148.0 does not restore on 1.149.0 - the roundtrip on it answers the error page once and the next start is a fresh app. The cause is a faster model update: the handler compares a copy of the bound values instead of a digest of the serialized model, so a delta roundtrip no longer serializes the whole model before `main( )` runs
- Launchpad: every roundtrip names the logon client (`sap-client`), so a tab in another client of the same host no longer turns the next event into `NO_DRAFT_ENTRY_OF_PREVIOUS_REQUEST_FOUND`. `cs_event-set_app_full_width` gives the app the launchpad's full width instead of the letterbox, and `cs_event-cross_app_nav_get_links` hands the intents the launchpad offers for a semantic object back to a backend event as JSON - what a smart-link popover lists, navigated to with `cs_event-cross_app_nav_to_ext`
- ABAP Cloud: the default bootstrap is `https://ui5.sap.com/resources/sap-ui-cachebuster/sap-ui-core.js` (SAPUI5) instead of the OpenUI5 CDN. The platform's own Content-Security-Policy header trusts the SAP hosts only, so a default installation showed a blank page. Every other system keeps `sdk.openui5.org`, and an exit that sets `src` is not touched
- Custom controls: the new `z2ui5.cc.HTMLFrame` shows an app's own HTML document in an iframe under the page's CSP and raises its `sapevent:` links and forms as the event `sapevent` with `action`, `getdata` and `postdata` - what `cl_gui_html_viewer` and its `SAPEVENT` are in the SAP GUI. `z2ui5.cc.FileUploader` has the property `maximumFileSize` (MB, 0 = no limit) and the event `fileSizeExceed`: a file over the limit is not read into the model. `z2ui5.cc.UploadSetExt` honors the upload set's own `maxFileSize` the same way
- `message_box_display( )`: an error box is never empty or missing. Type `error` over a value with nothing to show (an empty RAP `REPORTED`, an empty message table, an unbound reference) shows "The operation failed, no further details available", and an error message without a text shows a standard text with its message class and number. A RAP `FAILED` row with a `%FAIL-CAUSE` no longer ends in a runtime error. Error texts name what they are about: a reference handed to `_bind( )`, a bound attribute that cannot be reached, the row and the table of a cell binding that finds no attribute
- Language models: the released interface `z2ui5_if_ui5_llm` is one seam for apps and add-ons - `chat( )` with system prompt, conversation and options, raising `z2ui5_cx_ui5_llm`. `z2ui5_cl_ui5_llm` creates the providers: `create_claude( )`, `create_openai( )` (OpenAI, Azure OpenAI, Ollama, LM Studio, gateways) and `create_local( )` (rule-based, no HTTP, for 7.02 and tests). Keys, models and endpoints come from the app. `z2ui5_cl_ui5_llm=>guide( )` returns the guide to building apps in the version of the installed release
- `cs_event-offline_queue` (experimental): the events an app names wait in the browser while the backend cannot be reached - kept with their model changes across a reload and sent in order once the network is back. The page itself still needs the network to load. The "No internet connection" alert on an event is gone: a network failure is reported by the roundtrip itself, with Retry
- Developer tools: the new Journey tab records a click-through and exports it as an ABAP Unit test class that replays it on `z2ui5_cl_frontend_sim` ([abap2UI5/headless-frontend](https://github.com/abap2UI5/headless-frontend)). The footer button Copy is called Copy View, the export dialog has one Copy, and Report a Bug opens the bug report form of the abap2UI5 repository after it has copied the report. The export masks the `sap-contextid` and every JSON value under a key that names a secret. The view XML is no longer indented with the deprecated `XSLTProcessor`
- NetWeaver 7.02: the 7.02 build compiles and imports on 7.02 SP13
- `@abap2ui5/node-runtime`: `abap2ui5-transpile --unit-tests` writes the transpiler's ABAP Unit runner for your own test classes - `npx abap2ui5-transpile abap abap2ui5 --unit-tests`, then `node abap2ui5/index.mjs`. The package carries no test class of the framework, so the runner holds yours and nothing else
- Coding agents: a plugin for GitHub Copilot (`copilot plugin install abap2UI5/abap2UI5:plugin-copilot`) and the four skills in the Agent Skills format (`npx skills add abap2UI5/abap2UI5`), both generated from the Claude Code plugin's sources. Release assets: `backend-<version>.tar.gz.sha256` next to the backend already built and `abap2ui5-<version>.cdx.json`, the CycloneDX bill of materials of the release
- Many fixes: windowed tables (the order across window requests, an attribute refresh), the offline queue (kept across the hash routing's fragment, sent without the `navigator.onLine` gate), stateful sessions (rollback after an exception in `main( )`, memory released after the roundtrip), bookmarked drafts, the draft expiry, the Content-Security-Policy script hash, `set_focus` on a `sap.m.SearchField`, the favicon request of the start page, a subclass of the shipped user exit, the view builder's name checks, and the custom controls `z2ui5.cc.UITableExt`, `ExcelBridge`, `Websocket` and `HTMLFrame` - the full list is in the GitHub release notes

**Removed**
- BREAKING: the eight invisible custom controls `z2ui5.cc.Timer`, `Focus`, `Scrolling`, `Title`, `LPTitle`, `Favicon`, `History` and `Info` - a view that still names one fails to load → `cs_event-start_timer`, `set_focus`, `scroll_to` / `scroll_into_view`, `set_title`, `set_title_launchpad`, `set_favicon`, `hash_set( )` / `app_state_set_active( )` and `client->get( )-s_device` / `-s_ui5`
- BREAKING: the frozen package `src/99/01` - `z2ui5_cl_util`, `_db`, `_ext`, `_http`, `_log`, `_msg`, `_range`, `_xml`, `z2ui5_cx_util_error` and the table `Z2UI5_T_91` - moved to [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext). Code that still uses these objects keeps working once abap2UI5-ext is installed next to abap2UI5; the table and its data stay in the system

See [Deprecations](/resources/deprecations) for the migration of each.

## 1.148.0
2026-10-14
- `@abap2ui5/node-runtime` - **breaking for a host that loads `apps/index.mjs`**: `npx abap2ui5-transpile abap abap2ui5` now transpiles the framework and your own classes together, with one transpiler version, into a runtime of your own in `abap2ui5/`. Import `serve` from `./abap2ui5/host.mjs` instead of from `@abap2ui5/node-runtime`; `apps/index.mjs`, `--keep` and the apps folder are gone. Your tables are created in the SQLite database like the framework's, and a run takes about ten seconds. `abap2ui5-own-apps` is deprecated and stays, unchanged, for the hosts that still call it
- `@abap2ui5/node-runtime`: transpiler and runtime 2.14.5 and a newer open-abap-core - `ASSIGN COMPONENT` of a name with a dash, `rescale( )`, `CREATE DATA ... TYPE (name)` with a lower-case name, `cl_abap_tstmp=>add( )` keeping the fraction of a `timestampl`, and duplicate JSON keys read in document order. Eight framework unit tests that were skipped on Node run there now

## 1.147.0
2026-10-14
- Roundtrip monitor: a new released interface `z2ui5_if_ui5_monitor` - implement it in a class of your own and abap2UI5 calls it once per roundtrip (app, event, timings, sizes, errors). Off until the user exit sets the new field `check_monitor_active` of `ty_s_http_config_post`
- New custom controls: `z2ui5.cc.ExcelBridge` lets an app in the task pane of an Excel add-in write bound rows to the sheet and read the selection back ([`abap2UI5-addons/office-addin`](https://github.com/abap2UI5-addons/embed-excel)); `z2ui5.cc.NativeBridgeScan` scans a barcode inside the native mobile shell ([abap2UI5/mobile-shell](https://github.com/abap2UI5-addons/embed-mobile))
- Tables: copy to the clipboard with `sap.m.plugins.CopyProvider` (UI5 1.110 and later) through the shipped `z2ui5/model/clipboard`
- Embedded mode: `?z2ui5-bundle` also registers the frontend as `z2ui5.embed.frontend`; a host whose page is only the component can hand the URL hash back with `componentData.ownsHash: true` (hash routing, Back/Forward, a route restored on reload), and `componentData.ownsPage: true` hands it the whole page - the hash, the document title and the favicon, the global busy indicator and the browser's "leave page?" prompt; a component the host did not hand the page to leaves it alone, and its root is a `sap.m.NavContainer` instead of a full-screen `sap.m.App`, so the host keeps its page, its height and its theme background; the custom controls of `z2ui5_cci` / `z2ui5_ccc` load behind a proxy with a path prefix (SAP Build Work Zone, an approuter)
- Renaming: a renamed installation (the `rename_<name>` branches of `build-rename`) starts apps and finds its user exit again; `tools/bsp_rename/rename-bsp.mjs --backend <prefix>` makes a renamed frontend BSP call a backend renamed with `build-rename` (`frontend_deploy` branch `standard_<name>__<backend>`)
- Claude Code plugin: `/plugin marketplace add abap2UI5/abap2UI5`, then `/plugin install abap2ui5@abap2ui5` - the four agent skills, the MCP server, the commands `/abap2ui5:new-app`, `check`, `add-ai`, `find-sample`, `explain`, a reviewer subagent and a lint-on-edit hook
- Frontend delivery: the [abap2UI5/frontend](https://github.com/abap2UI5/frontend) branches `standard_new` and `cloud_new` carry one `z2ui5.embed.Container` that loads the frontend from the backend, so an abap2UI5 update needs no frontend pull. Same objects, names, endpoints and launchpad settings as `standard` and `cloud` - a system switches by pulling the other branch
- Performance: a bound table of flat rows and a flat structure are written to JSON directly (a start roundtrip with 4000 bound rows went from 1.1 s to 0.6 s); the draft keeps a digest of the model the browser holds instead of the text; the developer tools are a second bundle loaded the first time they open, so the page the browser loads first is about a fifth smaller; the UI5 libraries a view names load as their preload bundles; a view swap keeps the old view on screen until the new one has rendered
- `@abap2ui5/node-runtime`: transpiler and runtime 2.14.3 with `output/` in a folder per origin (an import of `output/<file>` by path changes), the new bin `abap2ui5-transpile`, TypeScript declarations, stateful sessions and one request at a time, `serve()` and `npm run express` answer only requests to loopback names unless `allowedHosts` / `ALLOWED_HOSTS` adds more, and a smaller package without unit tests and source maps. `initialize()` installs the user exit once (`initialize({ exit })` for an exit class of your own) and keeps each draft's app live next to its snapshot - the first load of a draft id skips the parse, and a draft id still continues from the state it named (a retry, Back/Forward, a bookmark); `initialize({ draftSweepMs })` sweeps expired drafts
- Many fixes: message boxes (braces in texts, type from the most severe message, an ID column shown as data), keyboard shortcuts, date and timestamp handling in the model, the navigation stack, the launchpad dirty flag, and the custom controls FileUploader, CameraPicture, CameraSelector, UITableExt, MultiInputExt and Focus - the full list is in the GitHub release notes

## 1.146.0
2026-09-29
- Embedded mode: a component loaded through `?z2ui5-bundle` (`z2ui5.embed.Container` of [abap2UI5/embed-control](https://github.com/abap2UI5-addons/embed-ui5-control)), or given `componentData.embedded = true` by a host's `ComponentContainer`, leaves the URL to its host - it neither reads nor writes the hash. A Fiori elements object page keeps its route across roundtrips
- Embedded mode: an app no longer takes the focus from the host page, leaves no `z2ui5` global behind, and its developer tools no longer capture the host's console and errors. Restart in the error dialog restarts the app in place instead of reloading the host's page
- Page transitions: `view_display( transition = ... )` animates the new main view (`slide`, `baseSlide`, `fade`, `flip`, `show`); `nav_app_leave( )`, the browser Back button and `transition_back = abap_true` play it reversed. Try them with the sample `Z2UI5_CL_SMP_APP_531`
- `cs_event-start_timer` takes `` `X` `` as its third argument to keep the busy indicator down for a tick
- Security: the default CSP allows `'wasm-unsafe-eval'` for scripts, so the WebAssembly barcode scanners (`sap.ndc.BarcodeScannerButton`, the BarcodeScanner of abap2UI5-addons) work; `'unsafe-eval'` stays out
- New on npm: `@abap2ui5/bsp` - a UI5 app as an abapGit BSP and back (`npx @abap2ui5/bsp app2bsp webapp --name ZMYAPP`, `bsp2app`, `check`)
- `@abap2ui5/node-runtime`: responses are compressed with gzip, a roundtrip with a large table is linear again, express 4 works next to express 5, own app classes that extend something load, and the test apps `ZCL_TST_*` are no longer in the package

## 1.145.0
2026-09-26
- Security: the default Content Security Policy no longer allows `'unsafe-inline'` or `'unsafe-eval'` for scripts. The page's one inline script runs by its SHA-256 hash, and the default names `img-src` and `media-src` explicitly - an exit that needs a cross-origin icon or sound host adds it there. On UI5 1.71 to 1.82, only a module a popup names in a binding type or `core:require` still needs `'unsafe-eval'`; switch it on in `z2ui5_if_ui5_exit`
- Several `z2ui5.Component` instances can run side by side on one page - a launchpad in keep-alive mode or a host that creates the component twice no longer corrupts the first one. A host app that embeds the component names its backend with `componentData.endpoint`
- Added `GET <node>?z2ui5-bundle`: the frontend as a script of its own, for a UI5 app that embeds the z2ui5 component instead of opening the page. Without the parameter a GET is the page, as before
- Node hosting: every release publishes `@abap2ui5/node-runtime` on npm - abap2UI5 transpiled to JavaScript, with `serve( )` and the downported ABAP sources for your own app classes
- The frontend's diagnostics also go to the browser console with `sap-ui-logLevel=WARNING`, and a keyboard shortcut can bind the `+` key (`"Ctrl++"`)
- An app class in a namespace (`/NS/CL_X`) survives reload, bookmark and Back/Forward through hash routing; URL parameters in front of the launchpad's `sap-startup-params` are kept
- The app start checks that a class named by the URL, the hash or the launchpad implements `z2ui5_if_app` before it is created
- `styles_css` from the user exit applies again
- Fixes in navigation (`nav_app_leave( )` two levels up and after an expired draft), in the model (a cleared table reference, empty date and time fields, negative UTC offsets), in popups during Back/Forward, in the CSRF check behind a proxy on :443, and in the 7.02 branch's test classes
- The view builder raises `VIEW_BUILDER_ERROR` on an attribute or element name that is no XML name, instead of producing a view the browser refuses
- The framework's own views and popups get component-prefixed ids (`<component>---mainView`); ids an app declares are unchanged. Only CSS or scripts that match the full rendered DOM id need a look

**Removed**
- BREAKING: the global `z2ui5` object - no `window.z2ui5` any more; the frontend keeps its state per component
- BREAKING: `cs_event-z2ui5` and the obsolete popup `z2ui5_cl_pop_js_loader` → a custom control in `z2ui5_ccc`
- BREAKING: raw JavaScript in `follow_up_action( )` → `cs_event-control_global`, `cs_event-control_by_id`, `cs_event-hash_back`, or a custom control in `z2ui5_ccc`
- BREAKING: `custom_js` and `title` in the user exit's HTTP config → a custom control in `z2ui5_ccc`; `cs_event-set_title`
- BREAKING: the `z2ui5.Util` and `z2ui5.Formatter` globals and the `z2ui5/Util` module → `core:require` of `z2ui5/model/formatter`

See [Deprecations](/resources/deprecations) for the migration of each.

## 1.144.1
2026-09-22
- Added app-owned hash routing: `client->hash_set( )` / `hash_replace( )` write the URL fragment (a pushed or a replaced history entry), `cs_event-hash_back` steps back with an optional fallback hash, `cs_event-hash_attach_changed` raises a backend event on a hash change the app did not make, and `cs_event-hash_routing` sets the routing mode. `app_state_set_active( )` keeps the id of the current app state in the URL, and `app_state_get_href( )` hands that share link to ABAP
- Added `s_ctrl-check_queue_last` on `_event( )`: an event fired while a round-trip is in flight is kept and sent after it, the last one wins — the flag for a live wire such as a search field. `s_ctrl-check_no_busy` keeps the busy overlay down on such a wire, so it no longer flashes over the field being typed into
- Added `a( t = … )` on the view builder: text passed as `t` renders literally, a brace or a backslash in it is shown instead of parsed as a binding. Use it for data and user input in a view attribute; `v` keeps the binding vocabulary
- `message_box_display( )` shows any data, not only messages — a table, a nested structure, a tree, an object, a number — and a box with details shows them open instead of behind a *Show details* link. Messages (BAPIRET2, T100, RAP, exceptions, …) are still recognized first and set severity and title
- `STORE_DATA` reads a model-path payload, so a handler can write browser storage too, not only a view wire
- `CONTROL_BY_ID` resolves the argument of `setCurrentStep` to a control, so a `Wizard` step can be set by id
- A misused view builder chain raises an exception the app can catch, instead of producing a broken view
- Performance: the view builder concatenates once per render, a conditional GET of the shell page is answered before the page is built, the XML templating preprocessor runs only for a view that uses templating, and several things the engine computed on every request are computed once
- The default response headers no longer include `Cross-Origin-Opener-Policy` — on a plain-HTTP system the browser ignored it and logged a console error on every start
- Hosting outside an SAP system: seams for the draft store and the environment, and the transpiled framework is packaged for npm (published as `@abap2ui5/node-runtime` from the next release on); every release carries the backend already built (`backend-<version>.tar.gz`)
- The start page no longer loses its second roundtrip, and the OData model is loaded only when an app uses it
- Many smaller fixes from code reviews of the ABAP and the frontend core

**Removed**
- BREAKING: the `view` parameter of `_bind( )` / `_bind_edit( )` — it had done nothing for a long time; delete it
- BREAKING: `set_push_state( )` / `cs_event-set_push_state`, `set_app_state_active( )` / `cs_event-set_app_state_active` and `cs_event-set_nav_routing` — renamed to `hash_set( )`, `app_state_set_active( )` and `cs_event-hash_routing` above; the wire values are unchanged
- BREAKING: `cs_event-clipboard_app_state` → `app_state_get_href( )` + `cs_event-clipboard_copy`
- BREAKING: `cs_event-wizard_set_next_step` → two `control_by_id` calls
- BREAKING: `cs_event-keyboard_set_mode` → the bound `inputMode` property of `z2ui5.cc.InputExt`, which survives a re-render
- BREAKING: `cs_event-nav_container_to` and its `nest_` / `nest2_` / `popup_` / `popover_` variants → `cs_event-control_by_id` with method `to`
- BREAKING: `cs_event-image_editor_popup_close`
- BREAKING: `_event( s_ctrl-check_allow_multi_req )` → `s_ctrl-check_queue_last`
- BREAKING: the pure UI5 options of `message_toast_display( )` and `message_box_display( )` (width, docking, animation and the like) — set them on the control through `cs_event-control_global`
- BREAKING: the released DDIC structure `Z2UI5_T_02` — name a type your own system has

See [Deprecations](/resources/deprecations) for the migration of each.

## 1.144.0
2026-08-30
- Added `client->_event( arg = … )`, the one-value spelling of `t_arg`. `arg = x` is exactly `t_arg = VALUE #( ( x ) )` — the client folds it into the same table, so the wire and `get_event_arg( )` are unchanged — and it exists because most event wires carry a single value (a row key, a `${$source>/…}`, one event parameter), where the table constructor is longer than the value inside it. Passing both appends `arg` behind the `t_arg` rows. From two values on, `t_arg` stays the right parameter: there is deliberately no `arg2`/`arg3`
- Added `client->_bind_path( val )`, the path form of `_bind( )` under a name of its own — what a bound aggregation, a `binding_call` filter/sorter and `bindElement` need. It is `_bind( val = … path = abap_true )`, byte for byte, and takes one parameter; combine `path` with `tab`/`tab_index`, `omit_initial`, `json` or `switch_default_model` and `_bind( )` is still the call. `path` stays on `_bind( )` and is not deprecated
- Frontend actions: `expandSelected` / `collapseSelected` on a tree table, `setBadgeMinValue` / `setBadgeMaxValue`, `IconPool.registerFont` for a custom icon font (`sap.tnt`'s SAP-icons-TNT is the common one — without the registration such an icon renders no glyph and logs nothing), and `addCustomCurrencies`, which MERGES codes rather than replacing the whole registration the way `setCustomCurrencies` does
- `NavContainer` `to( )` takes a typed page id plus an optional transition name, and `backToPage( )` no longer silently does nothing when handed a plain page id
- Event arguments: an empty string arrives as an empty string, and a date-valued argument travels as the LOCAL date instead of shifting a day west of the system's timezone
- `client->get( )-t_model_skipped` names the cells a model delta could not convert, instead of dropping them without a trace
- The page-location block is latched when its request is confirmed rather than when it is built, so an aborted first request no longer suppresses it for the rest of the session
- 7.02 / 7.31: a built-in function in a table-expression key no longer takes the whole class pool down at compile time (report #2664)
- `MultiInputExt` gained the suggestion-row half of `addValidator`
- Developer Tools: the cross-tab search moved onto a tab of its own

**Renamed — the old name still ships**
- `z2ui5_if_exit` is now `z2ui5_if_ui5_exit`. The old interface still ships and is still looked up and called, so every existing exit keeps working; rename at your leisure

**Removed**
- BREAKING: `z2ui5_if_types` is retired to `src/99` — every type it held now sits on the object that uses it (`ty_s_get` / `ty_s_event_control` / `ty_s_name_value` / `ty_t_name_value` / `cs_device` on `z2ui5_if_client`, the three HTTP config types on `z2ui5_if_ui5_exit`, `ty_s_draft` on `z2ui5_cl_ui5_srv_draft`). Nothing is deleted or reshaped: the interface ships unchanged from the frozen package, so `z2ui5_if_types=>…` still compiles, and every moved type is identical field for field

## 1.143.0
2026-08-16
- Added `z2ui5_cl_ui5_view_builder`, the view builder this documentation is written against: `factory( )` / `ele( )` / `tag( )` / `a( )` / `end( )` / `stringify( )`, with every UI5 control and property reachable because the builder knows none of them by name. `z2ui5_cl_xml_view` is frozen, not removed — it ships unchanged and keeps working
- The model is pushed **automatically** when an event roundtrip changed it. The framework compares the model before and after `main( )` and sends it to every open view slot when it differs, so a handler can no longer render stale by forgetting a call. An unchanged model sends no payload at all
- Error output: a 500 now carries the full diagnostic — the message chain, one block per exception (class, text, source position, kernel error id, public attributes) and the app / event / draft / url / system context. The error popup shows the messages only, with the detail one click away behind *Details* and in *Copy*
- The HTTP handler asks ICF to gzip its responses where the client accepts it — 70–85% less transfer on installations whose ICM profile does not compress already
- Added `_bind( json = abap_true )`: a bound string that already contains JSON is spliced into the model as a JSON node, for control properties that must receive an object (a `sap.ui.integration` Card manifest, whose keys are not valid ABAP field names)
- Control-valued event arguments now reach the backend as data — `ViewSettingsDialog.confirm`, `SinglePlanningCalendar.selectedDatesChange` and the like used to break serialization entirely
- Added `setP13nData` to `CONTROL_METHODS`, so seeding a `sap.m.p13n` panel no longer needs hand-written JavaScript
- `message_toast_display( )` / `message_box_display( )` queue follow-up actions: several calls in one roundtrip all show, in call order, after the view rendered
- The startup page was rebuilt — the five quickstart steps top to bottom, then one row per sample repository with its install status, and the system information as a popup
- Developer Tools: the POPUP/POPOVER tabs now follow a dialog closed without a roundtrip; empty tabs gray out instead of opening blank; the NEST/NEST2 and System tabs are gone
- The wire got leaner throughout (internal): action lists travel as real JSON arrays, session-constant browser data travels once per page load, a display action implies the slot teardown, and the routing mode is only re-sent when the frontend may not hold it
- Fixes: a pending backend timer no longer fires into a destroyed controller; an app switch clears the previous app's keyboard shortcuts; a nested view re-displayed without its MAIN view gets the model too; `cc/Storage` compares by value, so a structure can be stored and read back; the `MessageToast` `Popup.Dock` warning is gone; the default CSP no longer names `frame-ancestors` in the `<meta>` tag
- `src/99` test classes are back in CI: all 27 restored, the two disabled `xml_view` suites re-enabled, and the freeze now covers production code only

**Obsolete — still compiles, still works**
- `view_model_update( )`, `popup_model_update( )`, `popover_model_update( )` and the two nested variants now do **nothing**. The push is automatic; delete the calls when you next touch the app
- `_event_client( )` → `follow_up_action( )`, which is the same call in the same position
- `_bind( custom_mapper = … custom_filter = … )` → `omit_initial` / `omit_initial_paths` / `json`, or shape it in ABAP
- `cs_event-wizard_set_next_step` → two `control_by_id` calls, which additionally reach `goToStep`

**Removed**
- `set_nav_back( )` and `set_nav_routing( )` from `z2ui5_if_client`. Routing is `follow_up_action( val = cs_event-set_nav_routing t_arg = ( mode ) )` now; `set_push_state( )` and `set_app_state_active( )` stay and delegate to the events
- `cs_event-nav_to_route` → `nav_app_call( )`, which is the real navigation and pushes the same route history entry when routing is on
- `cs_event-history_back` → `follow_up_action( |history.back()| )`, or `nav_app_leave( )` to return through the app stack
- `VIEWNAME` from `z2ui5_if_types=>ty_s_get`. The framework never filled it — an app reading `client->get( )-viewname` has to drop the read
- `z2ui5_if_app~check_sticky` / `check_initialized` moved to the framework's own app wrapper. Both attributes stay and are kept in sync, so a **read** still sees the truth; a direct **write** is no longer honored — use `set_session_stateful( )` and `check_on_init( )`
- Curated formatter: `round2DP`, `dimensions`, `stockStatusState`, `stockStatusIcon`, `deliveryStatusState`. Rounding, joining and status-to-`ValueState` mapping are things ABAP finishes — bind the result. The date helpers and `expandInlineIcons` remain
- `render_documentation( )`, `render_system_popup( )` and `render_contribution( )` from `z2ui5_cl_ui5_app_start`, with `cs_event-open_info`, `cs_event-close` and `cs_event-open_debug` — internals of the framework's own start page

## 1.142.0
2026-07-20
- Added frontend action functions: `control_by_id`, `binding_call`
- Added new frontend events, e.g. `SYSTEM_LOGOUT` and `KEYBOARD_SET_MODE`
- Extended the Debug Tool with error/log tabs and export (renamed to Developer Tools)
- Performance: introduced delta data transfer — only changed fields/rows are sent to the backend
- Compatibility: UI5 1.71 / UI5 2.x fixes (lazy module loading, lifecycle, aggregation escaping)
- Security: error message sanitization, security response headers, fatal-error overlay
- Samples repository fully reworked
- Various small improvements and bug fixes

**Removed**
- `z2ui5_cl_util_api` and its environment-specific variants `z2ui5_cl_util_api_c` / `z2ui5_cl_util_api_s`. The methods were kept: `bal_*`, `tr_*`, `conv_get_itab_by_xlsx` / `conv_get_xlsx_by_itab` and `source_get_method` are now on `z2ui5_cl_util_ext`, the remaining ones on `z2ui5_cl_util`. Replace the `z2ui5_cl_util_api=>` prefix with the class that now holds the method
- `z2ui5_cl_pop_bal` (BAL message popup) — removed without a replacement. The other built-in popups were not removed; they moved into the frozen package and keep working unchanged

## 1.141.0
2025-12-14
- Added Image Editor popup for image manipulation
- Added Camera Selector control with facing mode support
- Added Camera Picture control with configurable height/width
- Implemented security headers in HTTP response handling
- Added experimental `check_on_event` method for improved event handling *(since adopted as a fully supported dispatch API alongside `CASE client->get( )-event`)*
- Added experimental `_event_nav_app_leave` method for navigation
- Improved error handling with enhanced error popup
- Updated ajson library to latest version
- Code quality improvements: refactoring, formatting, and ABAP Cloud ATC findings
- Various bug fixes and performance improvements

## 1.140.0
2025-09-15
- New User Exit Logic with greater customization options
- Added Data Binding with References
- Optimized Data Binding Logic for faster performance
- ABAP Cloud Compatibility Adjustments
- Bug fixes for Data Loss Protection
- Bug fixes for Stateful Functionality
- Various bug fixes and performance improvements

## 1.139.0
2025-06-26
- Improved documentation
- Added multiple new control properties
- Fixed Launchpad compatibility issues
- Various bug fixes and performance improvements

## 1.138.0
2025-03-31
- Introduced a Copy to Clipboard feature for improved usability
- Enhanced the BAL message popup with multiple improvements
- Resolved serialization issues for numeric values
- Fixed Launchpad compatibility problems with older UI5 versions
- Updated the bundled ajson library to the latest version

## 1.137.0
2025-01-26
- Introduced App State feature
- Added App State Persistence for Navigation
- Fixed long string bugs for older releases
- Resolved popup get value issues
- Ensured Launchpad compatibility with OpenUI5 2.x
- Multiple bug fixes and new properties added

## 1.136.0
2024-12-15
- Extended Model Handling with OData Support
- UI5 2.x Compatibility
- New Documentation
- Navigation Container in Popover
- New UI Controls: AvatarGroup, Viz Charts, and more
- SetMaxWidth for Launchpads
- Multiple bug fixes and new properties added

## 1.135.0
2024-10-27
- Stateful Session Handling
- Object List Item now supports "type" attribute
- Message Strip with formatted text options
- Customizable Icons for Links, Expandable Text with class attributes
- Improved Frontend File Organization
- Various bug fixes for Launchpad compatibility

## 1.134.0
2024-09-22
- Added Tile Controls
- Added Color Control
- Added Multiselect Feature for Popup to Select
- Added Data Loss Feature
- Separated Custom Controls & Layouts from abap2UI5 Core
- Multiple bug fixes and new properties added

## 1.133.0
2024-08-24
- Added Controls & Properties for Splitter, Grid, Generic Tag, Content Areas, Step Input, News Content, Numeric Content, etc.
- Added Shell Bar Properties & Events
- Added Side Navigation Properties & Events
- Added Color Picker Properties
- Updated Layout Management of Table Popups
- Fixed Low Release Compatibility of Method to Read Fix Values
- Multiple bug fixes and new properties added

## 1.132.0
2024-07-28
- Added Properties for Multi Input, Slider, Search Field, etc.
- Added Date Range Selection Control, etc.
- Fixed Generic Tile & Avatar Control
- Fixed Binding with Custom Mapper
- Fixed Downport Functionality
- Fixed ABAP 750 Syntax
- Multiple bug fixes and new properties added

## 1.131.0
2024-07-03
- Added Radio Button, Radio Button Group, Date Range Selector
- Added Popup Layout V2
- Fixed Launchpad Title
- Fixed Syntax for 7.50

## 1.130.0
2024-06-13
- Added Wizard Control, Wizard Steps
- Added Frontend Info CC with Device Information
- Fixed Binding Logic, bind_clear replaced
- Fixed Multiple Issues for Focus CC
- Added Message Strip Visible Property

## 1.129.0
2024-06-01
- Added New Attributes for FilterGroupItem Control
- Added New Attributes for VariantManagement Control
- Fixed Issues with Data Model & Binding Logic
- Addressed Fixes for SAP Fiori Launchpad Integration

## 1.128.0
2024-05-20
- Fixed Popover and Message Toast Adjustments
- Fixed Launchpad Compatibility
- Fixed Data Binding with Generic Data References
- Added New Properties for the XML View

## 1.127.0
2024-05-05
- Added New Properties for Range Slider and Status Indicator
- Added Message Toast & Message Box Improvements
- Added Support for Automatic Renaming
- Bug fixes and small improvements

## 1.126.0
2024-04-17
- Fixed XML View Extensions
- Improved Support for Attributes created with RTTI
- Updated Spreadsheet CC for OpenUI5 Compatibility

## 1.125.0
2024-04-06
- Fixed Binding for Attributes created with RTTI
- Added XML View Extensions
- Replaced Magic Numbers and Fixed Auto Renaming
- Added Download base64 Files
- Added Features for Interactive Charts

## 1.124.0
2024-04-01
- Data Binding Improvements
- Fixed Popup Handling
- Fixed App in App Handling
- Added New XML Properties for MultiInput and Table
- Added Table with Column Menu

## 1.123.0
2024-03-20
- Added Card Control
- Fixed Nested View Data Binding
- Fixed Boolean Type Conversion
- Added Popover in Popup
- Added New Control Properties

## 1.122.0
2024-03-11
- Added New Control Properties
- Improved F4-Dialog with Description
- Fixed JSON Handling for Type P
- Fixed Launchpad Compatibility for BTP and Title Handling

## 1.121.0
2024-03-01
- Fixed Launchpad Compatibility
- Added Custom Control Message Manager
- Fixed Issues for low UI5 releases

## 1.120.0
2024-02-25
- Added Templating
- Added Popup & Layout Functionality
- Fixed Debugging Tools XML Output
- Fixed Messaging

## 1.119.0
2024-02-16
- Added Source Code View for Debugging Tools
- Added New Parameters for the UI5 Tree Control
- Changed Design for Start Page

## 1.118.0
2024-02-08
- Replaced /ui2/cl_json with ajson
- Fixed Compatibility for Low Releases

## 1.117.0
2024-02-02
- Added NavContainer in Popups
- Added New Properties to XML View
- Improved POPUP_TO_SELECT (title, sorting, descriptions)
- Fixed Issues for ABAP for Cloud Readiness

## 1.116.0
2024-01-26
- Added StartUp App with Value Help
- Added Popup Error, Popup Range, Popup Table
- Added Custom Control Chart.js
- Fixed Popup Model Handling
- Bug fixes

## 1.115.0
2024-01-19
- Fixed Binding Logic
- Added Popups (Confirm, Inform, Select Entry, PDF View, Message View)

## 1.114.0
2024-01-12
- Fixed Cross App Navigation
- Fixed Table Output
- Changed Debugger Tools

## 1.113.0
2024-01-03
- Added New Debugging Tools
- Changed UI5 Module Loading
