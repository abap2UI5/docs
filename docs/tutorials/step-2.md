---
outline: [2, 4]
description: Render a UI5 XML view built entirely in ABAP with the view builder.
---
# Step 2: A First View

A page replaces the message box of Step 1. UI5 describes a screen as an XML
view; in abap2UI5 you write that view in ABAP, with
`z2ui5_cl_ui5_view_builder`. Only the body of `main` changes:

<!-- lifecycle: allow unconditional display — the first screen, before Step 3 introduces events and the check_on_* branches -->
```abap
CLASS zcl_app_walkthrough DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_app_walkthrough IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

            )->ele( `Shell`
                )->ele( `Page`
                    )->a( n = `title` v = `Walkthrough - Step 2`

                    )->tag( `Text`
                        )->a( n = `text` v = `Hello World` ).

    client->view_display( view->stringify( ) ).

  ENDMETHOD.
ENDCLASS.
```

::: tip You should see
A page with the title **Walkthrough - Step 2** and the text **Hello World**
in it. No message box this time.
:::

## The Four Verbs

The builder has four verbs and knows no control by name, so every UI5 control,
property and aggregation is available:

| | |
| --- | --- |
| `ele( )` | add a control and **descend** into it — for a container |
| `tag( )` | add a control and **stay** — for a leaf |
| `a( )` | set **one** attribute on the control the chain points at |
| `end( )` | ascend to the parent |

`n` is the **name** of the control or attribute, `v` is the **value** of the
attribute, and `ns` is the XML **namespace** prefix of the control (none for
`sap.m`, the default namespace of this view).

The single rule: `a( )` applies to the control the chain currently points at,
so a control gets its attributes *before* its first child. You write the root
`mvc:View` and its `xmlns` declarations yourself. `stringify( )` renders the
XML from the root, and `view_display( )` sends it to the browser.

The indentation mirrors the XML tree: `Text` sits inside `Page` inside
`Shell`. More on the [Building a View](/cookbook/view/definition) page.

To see the XML this chain produced, press `Ctrl+F12` in the running app and
open the **View & Data** tab of the
[developer tools](/get_started/hello_world#jump-into-the-code).

Next, the app gets its first button.
