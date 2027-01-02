---
outline: [2, 5]
samples:
  - z2ui5_cl_smp_app_381
  - z2ui5_cl_smp_app_382
  - z2ui5_cl_smp_app_008
  - z2ui5_cl_smp_app_452
  - z2ui5_cl_smp_app_467
  - z2ui5_cl_smp_app_474
  - z2ui5_cl_smp_app_502
  - z2ui5_cl_smp_app_512
description: Messages in abap2UI5 - message_toast_display( ) and message_box_display( ) with their parameters, the message shapes they accept (sy, BAPIRET2, a log, an exception), and the global call for plain UI5 options.
---
# Message

Two calls show a message to the user, each from an event branch of `main`:

| I want to… | Call |
| --- | --- |
| confirm something briefly, without a click | `client->message_toast_display( )` |
| show a message the user must close | `client->message_box_display( )` |
| show an error | ``message_box_display( text = … type = `error` )`` |
| show `sy`, a BAPIRET table or an exception | pass it to `message_box_display( )` as `text`, see [SY, BAPIRET, CX_ROOT](#sy-bapiret-cx-root) |
| ask a question and get the answer | `message_box_display( )` with `actions` and `onclose`, see [the parameters](#the-parameters-of-message-box-display) |

## Message Toast

A toast is a brief notification that disappears by itself:

```abap
client->message_toast_display( `this is a message` ).
```

A toast or a box sent in the same roundtrip as `nav_app_leave( )` or
`nav_app_call( )` is dropped with the screen. Pass `keep_messages = abap_true`
to the navigation call to show it in the next app.

## Message Box

The user has to close a message box:

```abap
client->message_box_display( `this is a message` ).
```

For an error, set the type:

```abap
client->message_box_display(
  text = `This is an error message`
  type = `error` ).
```

## SY, BAPIRET, CX_ROOT
`message_box_display( )` takes message structures, tables and objects as they
are. `message_toast_display( )` takes a text only.

### SY
```abap
MESSAGE ID `NET` TYPE `I` NUMBER `001` INTO DATA(lv_dummy).
client->message_box_display( sy ).
```
### BAPIRET
```abap
DATA lt_bapiret TYPE STANDARD TABLE OF bapiret2.
CALL FUNCTION `BAPI_USER_GET_DETAIL`
  EXPORTING
    username = sy-uname
  TABLES
    return   = lt_bapiret.
client->message_box_display( lt_bapiret ).
```
### CX_ROOT
```abap
TRY.
  DATA(lv_val) = 1 / 0.
CATCH cx_root INTO DATA(lx).
  client->message_box_display( lx ).
ENDTRY.
```
[`text`](#text) lists the other types it takes.

## Client Method or Global Object?

Use the client methods by default. The global call below does two things they
cannot: set a UI5 option that is no parameter, and show a message without a
roundtrip.

A **UI5 option** — where a toast docks, how wide the box is, its text
direction — goes into the last argument, which is the option object of
`sap.m.MessageToast` or `sap.m.MessageBox` 1:1:

```abap
" the display method IS the box type
client->follow_up_action(
  val   = client->cs_event-control_global
  t_arg = VALUE #( ( `MESSAGE_BOX` )
                   ( `error` )
                   ( `Not saved.` )
                   ( `{"contentWidth":"30rem"}` ) ) ).
```

`onClose` in the option object is the name of a backend event, as `onclose` is
in the client methods.

When an older app passes a UI5 option as a parameter and does not compile, see
[Deprecations](/resources/deprecations#the-ui5-options-of-message-toast-display-message-box-display).

Written **into a view attribute**, the global call runs without a roundtrip.
Extra arguments fill the `{0}`, `{1}` placeholders of the text:

```abap
)->tag( `Button`
    )->a( n = `text`  v = `Save`
    )->a( n = `press` v = client->follow_up_action(
                              val   = client->cs_event-control_global
                              t_arg = VALUE #( ( `MESSAGE_TOAST` )
                                               ( `show` )
                                               ( `{0} was pressed` )
                                               ( `${$source>/text}` ) ) ) )
```

`{0?on:off}` chooses between two texts by a true or false value:

```abap
)->tag( `ToggleButton`
    )->a( n = `text`  v = `Filter`
    )->a( n = `press` v = client->follow_up_action(
                              val   = client->cs_event-control_global
                              t_arg = VALUE #( ( `MESSAGE_TOAST` )
                                               ( `show` )
                                               ( `Filter {0?on:off}` )
                                               ( `${$parameters>/pressed}` ) ) ) )
```

See [Frontend Actions](/cookbook/event_navigation/frontend) for the other global
objects this call reaches.

## The Parameters of `message_box_display( )`

| Parameter | What it sets |
|---|---|
| `text` | what to show: a text, or a message structure, table or object |
| `type` | the kind of box, which decides icon and default title: `information` (the default), `warning`, `error`, `success`, `confirm`, `alert` or `show`. Not read when `text` holds messages: they bring their own type |
| `title` | the text of the title bar; empty means the title of the type |
| `actions` | the buttons |
| `onclose` | the backend event raised when the box closes |
| `emphasizedaction` | which of the actions is the emphasized button |
| `initialfocus` | the action (or control id) that has the focus when the box opens |
| `details` | a further text (or JSON) shown below the message |
| `styleclass` | one or more CSS classes added to the box |
| `icon` | the icon of the box instead of the one of the type: a `sap.m.MessageBox.Icon` name (`WARNING`) or a `sap-icon://` URI |

### `text`

`text` is `TYPE any`:

- **Messages** (`BAPIRET2`, `T100`, RAP, `symsg`, a log object, an exception)
  set the type and, unless you pass one, the title themselves. Several
  messages become one box with a list, typed by the most severe. An error
  message without a text gets a standard text with its message class and
  number.
- **Other data** (an HTML string, a business table, a nested structure, an
  object, a number) is rendered as it is; a table shows its first 100 rows.
- **An empty table or structure** shows no box, so a BAPI return table without
  messages needs no check. With ``type = `error` `` it shows *The operation
  failed, no further details available*, so an empty RAP `REPORTED` after a
  failed save still tells the user something.

### `details`

The text is shown already unfolded, and the *Show details* link of the box is
hidden. It is ignored when `text` fills the details itself: several messages,
or data such as a table.

### `actions` and `onclose`

`actions` are the buttons, as `sap.m.MessageBox.Action` names (`OK`,
`CANCEL`, `YES`, `NO`, `ABORT`, `RETRY`, `IGNORE`, `CLOSE`, `DELETE`) or as
free texts. Without `actions`, UI5's default for the type applies: `OK` for
information and success, `CLOSE` for error, `OK` and `CANCEL` for confirm. An
`onclose` handler should therefore not expect `OK` alone.

`onclose` is the name of a **backend** event that is raised when the box
closes. The action the user pressed arrives as the first event argument,
`get_event_arg( )`, so one handler tells `DELETE` from `CANCEL`.

A confirmation is one call and one branch:

```abap
ELSEIF client->check_on_event( `DELETE` ).
  client->message_box_display(
      text             = `Delete this entry?`
      type             = `confirm`
      actions          = VALUE #( ( `DELETE` ) ( `CANCEL` ) )
      emphasizedaction = `DELETE`
      onclose          = `DELETE_CONFIRMED` ).

ELSEIF client->check_on_event( `DELETE_CONFIRMED` ).
  IF client->get_event_arg( ) = `DELETE`.
    delete_entry( ).
  ENDIF.
```

The answer comes in a roundtrip of its own, and its argument is the button.
Store the key of the row in an attribute in the `DELETE` branch.

### `message_toast_display( )`

Three parameters: `text`, `duration` — the milliseconds the toast stays,
UI5's default is 3000 — and `onclose`, a backend event name raised when it
has gone. Every other option goes through the
[global call](#client-method-or-global-object).

## All of Them in One App

```abap
CLASS zcl_sample_message DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_message IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Messages`

                  )->tag( `Button`
                      )->a( n = `text`  v = `toast`
                      )->a( n = `press` v = client->_event( `TOAST` )
                  )->tag( `Button`
                      )->a( n = `text`  v = `box`
                      )->a( n = `press` v = client->_event( `BOX` )
                  )->tag( `Button`
                      )->a( n = `text`  v = `from an exception`
                      )->a( n = `press` v = client->_event( `EXC` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `TOAST` ).
      client->message_toast_display( `this is a message` ).

    ELSEIF client->check_on_event( `BOX` ).
      client->message_box_display( text = `This is an error message`
                                   type = `error` ).

    ELSEIF client->check_on_event( `EXC` ).
      TRY.
          DATA(lv_val) = 1 / 0.
        CATCH cx_root INTO DATA(lx).
          client->message_box_display( lx ).
      ENDTRY.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## More Than One Message at a Time

Pass a BAPI return table or a message log to `message_box_display( )`: the box
says how many messages there are and lists their texts. See
[Logging](/cookbook/translation_messages/logging) for the log objects it
reads.

For severities, long texts or sorting, show the messages in an
[internal table](/cookbook/model/tables), or in a `MessageView` or
`MessagePopover` as sample `Z2UI5_CL_SMP_APP_452` does.

This popup shows a `MessageView` in a `Dialog`. `mt_messages` has the fields
`type` (`Error`, `Warning`, `Success`, `Information`) and `title`:

```abap
)->ele( `Dialog`
    )->a( n = `title`             v = `Messages`
    )->a( n = `contentWidth`      v = `30rem`
    )->a( n = `contentHeight`     v = `20rem`
    )->a( n = `verticalScrolling` b = abap_false

    )->ele( `MessageView`
        )->a( n = `items` v = client->_bind( mt_messages )

        )->tag( `MessageItem`
            )->a( n = `type`  v = `{TYPE}`
            )->a( n = `title` v = `{TITLE}`

    )->end(

    )->ele( `endButton`
        )->tag( `Button`
            )->a( n = `text`  v = `Close`
            )->a( n = `press` v = client->follow_up_action( client->cs_event-popup_close ) ).
```

Give the dialog a `contentHeight`. `description` of a `MessageItem` adds a
long text behind the entry.

## Messages at a Field

The invisible control `z2ui5:MessageManager` hands a table of messages to UI5's
message model. A message with a `target` marks that field with its severity and
shows the text at the field. All messages are in the model `message`, which a
`MessagePopover`, a `MessageView` or a `List` can show:

```abap
" PUBLIC SECTION
TYPES: BEGIN OF ty_s_message,
         message TYPE string,
         type    TYPE string,
         target  TYPE string,
       END OF ty_s_message.
DATA mt_messages TYPE STANDARD TABLE OF ty_s_message WITH EMPTY KEY.
DATA mv_name     TYPE string.
```

```abap
)->tag( n = `MessageManager` ns = `z2ui5`
    )->a( n = `items` v = client->_bind( mt_messages )

)->tag( `Input`
    )->a( n = `value` v = client->_bind( mv_name )

)->ele( `List`
    )->a( n = `headerText` v = `Messages`
    )->a( n = `items`      v = `{message>/}`
    )->tag( `StandardListItem`
        )->a( n = `title` v = `{message>message}`
        )->a( n = `info`  v = `{message>type}` )
```

```abap
ELSEIF client->check_on_event( `SAVE` ).
  CLEAR mt_messages.
  IF mv_name IS INITIAL.
    mt_messages = VALUE #( ( message = `Enter a name`
                             type    = `Error`
                             target  = client->_bind_path( mv_name ) ) ).
  ENDIF.
```

- The view declares `xmlns:z2ui5="z2ui5.cc"`.
- The table is the whole truth: a row added appears, a row removed disappears,
  also at the field. Clear it at the start of every check.
- The columns are `message`, `description` (long text), `type` (`Error`, the
  default, `Warning`, `Success`, `Information`), `target`, `additionaltext` and
  `code`. Leave out what you do not use.
- The target of a table cell is the path of the table, the row counted from 0
  and the column: `|{ client->_bind_path( mt_rows ) }/1/NAME|`.
- The model also holds what UI5 itself refuses, such as letters in a field with
  an integer type ([Binding](/cookbook/model/binding#a-binding-with-a-ui5-type)).

For one or two fields, a bound
[`valueState`](/cookbook/model/binding#validation-with-valuestate) is enough.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| MessageToast via the Global Object (A) | [`Z2UI5_CL_SMP_APP_381`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_381.clas.abap) |
| MessageBox, Types and Custom Actions | [`Z2UI5_CL_SMP_APP_382`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_382.clas.abap) |
| MessageBox from SY, BAPIRET2 or Exception | [`Z2UI5_CL_SMP_APP_008`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_008.clas.abap) |
| MessageView and MessagePopover (A) | [`Z2UI5_CL_SMP_APP_452`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_452.clas.abap) |
| Message Model and MessageManager (C) | [`Z2UI5_CL_SMP_APP_467`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_467.clas.abap) |
| MessagePopover URL Policy (A) | [`Z2UI5_CL_SMP_APP_474`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_474.clas.abap) |
| MessageBox for Any Data | [`Z2UI5_CL_SMP_APP_502`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_502.clas.abap) |
| MessageBox via the Global Object (A) | [`Z2UI5_CL_SMP_APP_512`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_512.clas.abap) |

<!-- samples:end -->
