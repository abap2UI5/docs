---
outline: [2, 4]
description: The rules that decide whether an abap2UI5 app works, on one page - the single main( ) entry, the dispatch chain, public bound attributes, state in attributes, the aggregation rules - each with the recipe that explains it.
---
# Cheat Sheet

Two tables on one page. The first answers "which call do I need", the second
lists the rules that decide whether an app works. Every row links to the page
that explains it in full.

## I Want To…

| I want to… | Write | More |
|---|---|---|
| show the screen | `client->view_display( view->stringify( ) )` | [Building a View](/cookbook/view/definition) |
| show a value | ``)->tag( `Text` )->a( n = `text` v = client->_bind( name ) )`` | [Binding](/cookbook/model/binding) |
| let the user edit a value | ``)->tag( `Input` )->a( n = `value` v = client->_bind( name ) )`` — the same `_bind( )`, what the user typed is in `name` on the next roundtrip | [Binding](/cookbook/model/binding#editing-data) |
| react to a button | ``)->a( n = `press` v = client->_event( `SAVE` ) )``, then ``ELSEIF client->check_on_event( `SAVE` ).`` | [Handling Events in ABAP](/cookbook/event_navigation/backend) |
| send a value with the event | ``client->_event( val = `SHOW` arg = `${PRODUCT}` )``, then `client->get_event_arg( )` | [Handling Events in ABAP](/cookbook/event_navigation/backend#source) |
| show a short message | ``client->message_toast_display( `saved` )`` | [Message](/cookbook/translation_messages/message) |
| show a message the user must close | ``client->message_box_display( text = `not found` type = `error` )`` | [Message](/cookbook/translation_messages/message#message-box) |
| open a popup | `client->popup_display( popup->stringify( ) )` | [Popup](/cookbook/popup_popover/popup) |
| close the popup | `client->popup_destroy( )` | [Popup](/cookbook/popup_popover/popup) |
| start another app | `client->nav_app_call( NEW zcl_other_app( ) )` | [Navigating Between Apps](/cookbook/event_navigation/navigation/inner_app) |
| go back to the calling app | `client->nav_app_leave( )` | [Navigating Between Apps](/cookbook/event_navigation/navigation/inner_app) |
| read what the sub-app left | `CAST zcl_other_app( client->get_app_prev( ) )` | [Navigating Between Apps](/cookbook/event_navigation/navigation/inner_app) |
| know that the sub-app came back | `client->check_on_nav_back( )` | [Navigating Between Apps](/cookbook/event_navigation/navigation/inner_app) |
| set the focus | ``client->follow_up_action( val = client->cs_event-set_focus t_arg = VALUE #( ( `id_input` ) ) )`` | [Focus](/cookbook/browser_interaction/focus) |
| run `main` again after a delay | ``client->follow_up_action( val = client->cs_event-start_timer t_arg = VALUE #( ( `TICK` ) ( `2000` ) ) )`` | [Timer](/cookbook/browser_interaction/timer) |
| run `main` every few seconds | ``client->timer_set( event = `TICK` delay_ms = 2000 )`` | [Timer](/cookbook/browser_interaction/timer) |
| copy a text to the clipboard | ``client->follow_up_action( val = client->cs_event-clipboard_copy t_arg = VALUE #( ( mv_text ) ) )`` | [Clipboard](/cookbook/browser_interaction/clipboard) |
| open a URL of the same origin in a new tab | `client->follow_up_action( val = client->cs_event-open_new_tab t_arg = VALUE #( ( mv_url ) ) )` | [URL Handling](/cookbook/browser_interaction/url_handling), also for an address on another host |
| show more than 100 table rows | ``client->follow_up_action( val = client->cs_event-set_size_limit t_arg = VALUE #( ( `1000` ) ( client->cs_view-main ) ) )`` | [More than 100 Rows](/cookbook/model/size_limit) |
| send a file to the browser | `client->follow_up_action( val = client->cs_event-download_b64_file t_arg = VALUE #( ( mv_data_url ) ( mv_file_name ) ) )` | [Upload, Download](/cookbook/device_capabilities/upload_download) |

The value of an attribute goes into one of three parameters of `a( )`:

| Parameter | Use it for | Example |
|---|---|---|
| `v` | a binding, an event, constant text | ``)->a( n = `text` v = `Save` )`` |
| `b` | an ABAP boolean | ``)->a( n = `enabled` b = mv_edit_mode )`` |
| `t` | text that comes from data | ``)->a( n = `title` t = ms_order-customer )`` |

## Golden Rules

| Rule | Why it matters |
|---|---|
| Implement `z2ui5_if_app` and put everything in the single `main` method | It is the only entry point the framework calls — on the initial load *and* on every user interaction → [App Structure](/cookbook/event_navigation/life_cycle) |
| Dispatch with one `IF` / `ELSEIF` chain over `check_on_init( )`, `check_on_navigated( )` and `check_on_event( )` | `check_on_init( )` implies `check_on_navigated( )`, so init goes first; separate `IF` blocks let two branches run in the same roundtrip → [App Structure](/cookbook/event_navigation/life_cycle) |
| Always call `view_display( )` in the `check_on_navigated( )` branch | After a sub-app returns via `nav_app_leave( )`, the browser still shows *its* view — without a re-display the user is left on a stale or blank screen → [Navigation](/cookbook/event_navigation/navigation/inner_app) |
| Declare every attribute you bind in the `PUBLIC SECTION` | Binding works via dynamic `ASSIGN` and cannot reach `PROTECTED` / `PRIVATE`; the roundtrip fails with `BINDING_ERROR` → [Binding](/cookbook/model/binding) |
| Keep state in attributes, not in local variables | Between two events the app instance is serialized into the [app draft](/get_started/glossary) on the SERVER and read back — attributes survive at any visibility; locals, `DATA(...)` declarations, open cursors and locks do not → [Statefulness](/cookbook/expert_more/statefulness) |
| Respect the UI5 aggregation rules even though the builder does not enforce them | The builder lets you nest anything inside anything; UI5 does not, and the mismatch surfaces as broken rendering rather than a syntax error → [Building a View](/cookbook/view/definition) |
| Never use a deprecated UI5 control | It renders today and vanishes on the next UI5 upgrade — and the XML is passed through unchanged, so nothing in the framework stops you → [linter](/advanced/linter), which reports it against the release your system runs |
| Build the app from the framework alone first, and look at the add-ons only for a larger feature | A dialog, a question or a value help is a few lines of your own and needs nothing installed beside abap2UI5. An add-on is a second installation, so it earns its place with a feature that would be a project of its own, such as saved table layouts or select-options with variants → [Add-ons](/resources/addons) |
| Use backtick string literals (`` ` ``) | Project-wide convention in the framework, the samples and this documentation; keeps ABAP string handling consistent |

::: warning An ABAP flag passed as `v` does not reach the view as a boolean
`a( )` takes **either** `v` — any string expression — **or** `b`, an ABAP boolean. Only `b` converts, and it is the form to use whenever the value comes out of ABAP:

```abap
    )->tag( `Button`
        )->a( n = `text`    v = `Save`
        )->a( n = `enabled` b = abap_false )   " → enabled="false"
```

Through `v` a bare flag does not compile, because `v` is a string and a `c` field is not type-compatible with it. A flag-valued expression such as `xsdbool( … )` does compile and is written as it is: `abap_true` arrives in the view as `enabled="X"` and `abap_false` as an empty value. But `X` is not the `true` UI5 expects. There is no syntax error: the view renders, and on 1.71 the control is disabled.

A **literal** is a string and belongs in `v`, unquoted by any flag variable:

```abap
    )->a( n = `enabled` v = `false` )
```

Any expression that yields a flag works in `b`, so there is no reason to convert by hand: `` )->a( n = `visible` b = xsdbool( lines( mt_item ) > 0 ) ) ``.
:::

## Next Steps

- [Common Failures](/cookbook/troubleshooting/common_failures) — symptoms and their usual causes
