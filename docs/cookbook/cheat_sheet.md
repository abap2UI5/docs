---
outline: [2, 4]
description: The rules that decide whether an abap2UI5 app works, on one page - the single main( ) entry, the dispatch chain, public bound attributes, state in attributes, the aggregation rules - each with the recipe that explains it.
---
# Cheat Sheet

The calls an app needs most, and the rules that decide whether it works. Each
row links to the page with the details.

## I Want To…

| I want to… | Write | More |
|---|---|---|
| show the screen | `client->view_display( view->stringify( ) )` | [Building a View](/cookbook/view/definition) |
| show a value | ``)->tag( `Text` )->a( n = `text` v = client->_bind( name ) )`` | [Binding](/cookbook/model/binding) |
| let the user edit a value | ``)->tag( `Input` )->a( n = `value` v = client->_bind( name ) )`` — the same `_bind( )`, what the user typed is in `name` on the next roundtrip | [Binding](/cookbook/model/binding#editing-data) |
| mark a wrong field | ``)->a( n = `valueState` v = client->_bind( mv_state ) )``, then ``mv_state = `Error`.`` in the handler | [Binding](/cookbook/model/binding#validation-with-valuestate) |
| react to a button | ``)->a( n = `press` v = client->_event( `SAVE` ) )``, then ``ELSEIF client->check_on_event( `SAVE` ).`` | [Handling Events in ABAP](/cookbook/event_navigation/backend) |
| send a value with the event | ``client->_event( val = `SHOW` arg = `${PRODUCT}` )``, then `client->get_event_arg( )` | [Handling Events in ABAP](/cookbook/event_navigation/backend#source) |
| show a short message | ``client->message_toast_display( `saved` )`` | [Message](/cookbook/translation_messages/message) |
| show a message the user must close | ``client->message_box_display( text = `not found` type = `error` )`` | [Message](/cookbook/translation_messages/message#message-box) |
| ask a yes/no question | ``client->message_box_display( text = `Delete?` type = `confirm` onclose = `ANSWER` )``, then `` client->get_event_arg( ) = `OK` `` | [Message](/cookbook/translation_messages/message#actions-and-onclose) |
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
| Implement `z2ui5_if_app` and put everything in the single `main` method | The framework calls it on the first load *and* on every event → [App Structure](/cookbook/event_navigation/life_cycle) |
| Dispatch with one `IF` / `ELSEIF` chain over `check_on_init( )`, `check_on_navigated( )` and `check_on_event( )` | `check_on_init( )` implies `check_on_navigated( )`, so init goes first; separate `IF` blocks let two branches run in the same roundtrip → [App Structure](/cookbook/event_navigation/life_cycle) |
| Always call `view_display( )` in the `check_on_navigated( )` branch | After a sub-app leaves, the browser still shows *its* view, or a blank screen → [Navigation](/cookbook/event_navigation/navigation/inner_app) |
| In an event handler, call `view_display( )` only when the view structure changes | Changed bound attributes are sent by themselves; a new view on every event costs scroll position, focus and time → [App Structure](/cookbook/event_navigation/life_cycle#the-view-is-only-sent-when-you-call-view-display) |
| Declare every attribute you bind in the `PUBLIC SECTION` | The framework cannot reach `PROTECTED` or `PRIVATE` attributes; the roundtrip fails with `BINDING_ERROR` → [Binding](/cookbook/model/binding) |
| Keep state in attributes, not in local variables | Between two events the app lives in the [app draft](/get_started/glossary) on the server: serializable attributes of any visibility survive, local variables, open cursors and locks do not → [Statefulness](/cookbook/expert_more/statefulness) |
| Respect the UI5 aggregation rules even though the builder does not enforce them | The builder nests anything inside anything; UI5 does not, and the result is a broken screen, not a syntax error → [Building a View](/cookbook/view/definition) |
| Never use a deprecated UI5 control | A UI5 upgrade can remove it, and the framework does not check for it. The [linter](/advanced/linter) does, against the release your system runs |
| Use an add-on only for a larger feature | A dialog, a question or a value help is a few lines of your own. An add-on is a second installation; it pays off for saved table layouts or select-options with variants → [Add-ons](/resources/addons) |
| Use backtick string literals (`` ` ``) | The convention of the framework, the samples and this documentation |

::: warning An ABAP flag passed as `v` does not reach the view as a boolean
Only `b` converts an ABAP boolean. Use it whenever the value comes out of ABAP:

```abap
    )->tag( `Button`
        )->a( n = `text`    v = `Save`
        )->a( n = `enabled` b = abap_false )   " → enabled="false"
```

- **A bare flag in `v`** does not compile: `v` is a string, and a `c` field is not type-compatible with it.
- **An expression such as `xsdbool( … )` in `v`** compiles, but is written as it is: `enabled="X"`, or an empty value. UI5 expects `true`. The view renders, and on 1.71 the control is disabled.

A **literal** is a string and belongs in `v`:

```abap
    )->a( n = `enabled` v = `false` )
```

`b` takes any expression that yields a flag: `` )->a( n = `visible` b = xsdbool( lines( mt_item ) > 0 ) ) ``.
:::

## Next Steps

- [Common Failures](/cookbook/troubleshooting/common_failures) — symptoms and their usual causes
