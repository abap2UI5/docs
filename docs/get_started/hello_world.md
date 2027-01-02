---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_493
description: Your first abap2UI5 app - one ABAP class with a view, two-way data binding and an event, explained line by line.
---
# Hello World

The smallest abap2UI5 app is one class with one method. Create a class named
`ZCL_APP_HELLO_WORLD` in your system, copy this into it and activate it:

```abap
CLASS zcl_app_hello_world DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_app_hello_world IMPLEMENTATION.
  METHOD z2ui5_if_app~main.
    client->message_box_display( `Hello World` ).
  ENDMETHOD.
ENDCLASS.
```

Open the abap2UI5 startup page, the page the
[Quickstart](/get_started/quickstart#_3-first-launch) ends on. Enter
`ZCL_APP_HELLO_WORLD` in the input field (after an earlier check, press
**Edit** first), press **Check**, and click the link under **Step 5**. A new
tab shows the message box **Hello World** on an otherwise empty page.

That is a complete abap2UI5 app: no frontend project and no OData service.

## Starting an App by URL

`?app_start=<class>` appended to the address of the startup page starts that
app directly:

```
https://<host>:<port>/sap/bc/z2ui5?app_start=zcl_app_hello_world
```

A browser bookmark, a Launchpad tile and every sample catalog use this form.

If the app does not start:

| Message | Cause |
| --- | --- |
| **Check**: `Class ZCL_APP_HELLO_WORLD does not exist or does not implement z2ui5_if_app`<br>URL: `The app 'ZCL_APP_HELLO_WORLD' does not exist in the system or does not implement z2ui5_if_app.` | a typo in the name, the class is not activated yet, or `INTERFACES z2ui5_if_app` is missing |
| **Check**: `Class ZCL_APP_HELLO_WORLD could not be loaded: …` | the class exists but has a syntax error, or something it uses is missing; the text after the colon says what |

Failures *after* this point — an app that renders empty, a binding that does
not update, an error view on a roundtrip — are in
[Common Failures](/cookbook/troubleshooting/common_failures) with symptom,
cause and fix.

::: tip **Naming**
Name your own apps in your customer namespace (`Z...`/`Y...`). The `Z2UI5_`
prefix is reserved for the framework and its samples.
:::

::: warning **Code from an older blog, or from an AI assistant?**
Much of what was written about abap2UI5 before release 1.143 — and so much of
what an assistant remembers — builds views and binds data with calls that are
gone since 1.151. If a snippet does not compile, look its names up in
[Deprecations](/resources/deprecations): every removed name with what replaced
it. Working with an assistant, give it the [MCP server](/advanced/mcp_server): it
reads the current API and checks the code before you run it.
:::

## A Real Screen, an Event and Data Exchange

A real app has three more things: a **view** (the screen), **data** that
travels to the screen and back, and an **event** (what the user did). This
second class has all three. Start it like the first one.

```abap
CLASS zcl_app_hello_screen DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA name TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_app_hello_screen IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      name = `World`.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->a( n = `title` v = `abap2UI5 - Hello World`

                      )->tag( `Input`
                          )->a( n = `value` v = client->_bind( name )
                      )->tag( `Button`
                          )->a( n = `text`  v = `Say Hello`
                          )->a( n = `press` v = client->_event( `SAY_HELLO` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `SAY_HELLO` ).

      client->message_toast_display( |Hello { name }!| ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

Type a name, press the button, and the toast greets it. Four things happen,
none of them with JavaScript or data transfer code of your own:

- `check_on_navigated( )` is true when the screen has to be drawn: on the
  first call, and whenever the user comes back to this app
- the **view** is a UI5 XML view, built in ABAP with `z2ui5_cl_ui5_view_builder`
- `client->_bind( name )` ties the input to the public attribute, so what the
  user types is in `name` on the next roundtrip
- `client->_event( )` sends the button press back to `main`, and
  `check_on_event( )` catches it

::: tip **Below ABAP 7.40**
The system rejects the inline declaration `DATA(view) = …`. Declare the
variable first, `DATA view TYPE REF TO z2ui5_cl_ui5_view_builder.`, and begin
the chain with `view = …`. A method call alone is no condition there either:
write `IF client->check_on_navigated( ) IS NOT INITIAL.`, and the same for
`check_on_event( )`. The same goes for every example of this manual:
[Downporting](/advanced/downporting#how-it-works) lists the syntax to rewrite.
:::

## Jump into the Code

Press `Ctrl+F12` in any running app to open the **Developer Tools** — the
problems, every roundtrip with its request and response, the rendered view XML
and the model data of the view and of every popup. Look there first when
something does not render as expected:

![The Developer Tools opened with Ctrl+F12 over the Hello World app: the Overview tab with app class, draft id, last event and the view slots](/get_started/image-2.webp)

## Where Next

**Next: the [Tutorial](/tutorials/).** It takes these two classes apart and
grows them into a complete app, one concept per step. Every step is a complete
class you can run in the browser.

### Later

- **Something does not work?**
  [Common Failures](/cookbook/troubleshooting/common_failures) lists symptom,
  cause and fix.
- **Read an app that already does it.** The
  [sample catalog](https://abap2ui5.github.io/samples-site/){target="_self"}
  holds hundreds of working apps with their ABAP printed in full.
- **Look a pattern up.** The [Cookbook](/cookbook/) is the reference for
  everyday work.
- **Go live.** Read the [Go-Live Checklist](/configuration/productive_usage)
  before the first go-live.
- **Need somebody's approval?** Send them
  [the case for abap2UI5](https://abap2ui5.github.io/docs-manager/){target="_self"}.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basics I — Hello World, the Smallest App | [`Z2UI5_CL_SMP_APP_493`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_493.clas.abap) |

<!-- samples:end -->
