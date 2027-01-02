---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_489
description: Push from the server into an abap2UI5 app with an ABAP Push Channel - the APC and AMC setup on the server, and the WebSocket control that hands every message to the backend as an event.
---
# WebSocket

Use a WebSocket when the server has to *push*, as for a news feed, a job status or a chat. The server side is SAP's standard WebSocket stack; the control `z2ui5:Websocket` turns every message into an abap2UI5 event, without JavaScript in the app.

| Layer | Purpose |
|---|---|
| **APC** (ABAP Push Channel, `SAPC`) | Exposes the WebSocket endpoint over HTTP/S |
| **AMC** (ABAP Messaging Channel, `SAMC`) | Distributes messages inside the system; any program authorized for the channel can send |
| **`z2ui5:Websocket`** in the view | Opens the socket, hands every message to the backend as an event |

## Server Side

1. In `SAMC`, create an application (here `Z2UI5_SAMPLE`) with a channel `/news_feed` of message type `TEXT`. Its list of authorized programs must name the class that sends and the APC handler class that receives.
2. Create the handler class, a subclass of `cl_apc_wsp_ext_stateless_base`. It binds the channel when a browser connects, so every message of the channel goes to that socket:

```abap
METHOD if_apc_wsp_extension~on_start.

  TRY.
      DATA(binding) = i_context->get_binding_manager( ).
      binding->bind_amc_message_consumer( i_application_id = `Z2UI5_SAMPLE`
                                          i_channel_id     = `/news_feed` ).
    CATCH cx_root INTO DATA(error).
      MESSAGE error TYPE 'X'.
  ENDTRY.

ENDMETHOD.
```

   Redefine `if_apc_wsp_extension~on_message` as well. It receives what a client sends; for a feed that only goes from the server to the browser, leave it empty. If you do read the message, catch `cx_apc_error` around `get_text( )`: a binary frame has no text, and any client can send one.

3. In `SAPC`, create an application (here also `Z2UI5_SAMPLE`) with that handler class.
4. In `SICF`, activate the node of the application, `/sap/bc/apc/sap/<application>`.

An authorized program then broadcasts with:

```abap
DATA(lo_producer) = CAST if_amc_message_producer_text(
    cl_amc_channel_manager=>create_message_producer(
        i_application_id = `Z2UI5_SAMPLE`
        i_channel_id     = `/news_feed` ) ).
lo_producer->send( i_message = `New order arrived` ).
```

`Z2UI5_CL_SMPS_APP_489_WS` in the samples-stack repository is such a handler. It comes with both channels and the app listed below; only the `SICF` node is left to activate.

## Client Side

The invisible custom control `z2ui5:Websocket` keeps the connection to the APC endpoint open across roundtrips. Every text message lands in the bound `value` and fires `received`, an ordinary backend event. The control does not send: an app publishes from ABAP through AMC, as above.

```abap
CLASS zcl_sample_websocket DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mv_message  TYPE string.
    DATA mv_error    TYPE string.
    DATA mt_messages TYPE string_table.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_websocket IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`       v = `sap.m`
              )->a( n = `xmlns:mvc`   v = `sap.ui.core.mvc`
              )->a( n = `xmlns:z2ui5` v = `z2ui5.cc`

              )->ele( `Page`
                  )->a( n = `title` v = `News Feed`

                  )->tag( n = `Websocket` ns = `z2ui5`
                      )->a( n = `path`     v = `/sap/bc/apc/sap/z2ui5_sample`
                      )->a( n = `value`    v = client->_bind( mv_message )
                      )->a( n = `received` v = client->_event( `RECEIVED` )
                      )->a( n = `error`    v = client->_event( val   = `WS_ERROR`
                                                               t_arg = VALUE #( ( `${$parameters>/code}` )
                                                                                ( `${$parameters>/message}` ) ) )
                  )->tag( `MessageStrip`
                      )->a( n = `text`    v = client->_bind( mv_error )
                      )->a( n = `type`    v = `Error`
                      )->a( n = `visible` v = |\{= ${ client->_bind_path( mv_error ) } !== '' \}|
                  )->ele( `List`
                      )->a( n = `items` v = client->_bind( mt_messages )
                      )->ele( `items`
                          )->tag( `StandardListItem`
                              )->a( n = `title` v = `{TABLE_LINE}` ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `RECEIVED` ).
      INSERT mv_message INTO mt_messages INDEX 1.

    ELSEIF client->check_on_event( `WS_ERROR` ).
      mv_error = |Push channel { client->get_event_arg( 1 ) }: { client->get_event_arg( 2 ) }|.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

The `RECEIVED` handler only changes bound data, so the view and its connection stay. A `view_display( )` builds a new control, which opens a new connection.

| Property | |
|---|---|
| `path` | the APC path, resolved against the page's origin (`/sap/bc/apc/sap/<application>`); a full `ws://` or `wss://` URL is taken as it is |
| `value` | the text of the message currently reported to the backend |
| `checkActive` | `false` closes the connection; `true` again opens it — the way to pause a feed from ABAP. Default `true` |
| `checkRepeat` | `false` closes the connection after the first message. Default `true` |

| Event | |
|---|---|
| `received` | one message arrived and `value` holds it |
| `error` | the connection could not be opened or was closed without the app asking; `code` is the WebSocket close code (`1006` for a handshake that never completed — an inactive ICF node, a rejected logon, an unknown APC application) or `CONSTRUCT` when the browser refused the URL, `message` the text |

- **Queue.** The browser queues messages and errors and hands them over one per roundtrip, in order. The queue holds 100 items; when it is full, new ones are dropped and logged in the browser console.
- **Reconnect.** After a connection the app did not close, the control reconnects after half a second, and every failed attempt doubles the delay, up to eight seconds. After five failed attempts in a row it stops until `path` changes or `checkActive` is switched off and on again. A connection that closes again within ten seconds counts as a failed attempt; a message that arrives resets the count. Each failure fires `error`.

## When to Reach For It

A WebSocket costs a permanent connection per open app. Use it where a message has to arrive at once: live dashboards, chats, the status of a background job. For *"refresh every few seconds"* the [Timer](/cookbook/browser_interaction/timer) is cheaper.

::: warning
ABAP Push Channels and ABAP Messaging Channels need Standard ABAP, from 7.40 SP05 on. They are not available in ABAP Cloud (BTP ABAP Environment, S/4 Public Cloud). The package in [samples-stack](https://github.com/abap2UI5/samples-stack) needs 7.50.
:::

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Websocket — News Feed — connect, publish, count the active connections - no JavaScript | [`Z2UI5_CL_SMPS_APP_489`](https://github.com/abap2UI5/samples-stack/blob/main/src/07/z2ui5_cl_smps_app_489.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `07-amc-apc` |

<!-- samples:end -->
