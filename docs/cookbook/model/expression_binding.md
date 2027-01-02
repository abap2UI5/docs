---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_027
description: Expression binding in abap2UI5 - computing values, conditions and string operations in the browser with {= ... }, composed from client->_bind( ) paths.
---
# Expression Binding

Expression binding computes values in the XML view with JavaScript-like expressions. Calculations, logical conditions and string operations run on the frontend, without a server roundtrip.

The syntax `{= ... }` marks a UI5 expression binding. Inside it, use JavaScript operators and functions (`===`, `? :`, `Math.max`) and reference a model property with `$` in front of its binding:

```abap
)->a( n = `visible` v = `{= $` && client->_bind( quantity ) && ` === 500 }`   " {= ${/QUANTITY} === 500 }
```

In a row template the path is relative to the row: `` v = `{= ${STATUS} === 'E' ? 'Error' : 'None' }` ``.

An expression only reads. A control bound this way never writes back to ABAP.

## Calculate the Maximum Value on the Frontend

The first two inputs use a UI5 type binding (`{ type: ..., path: "..." }`) for integer validation. The third uses an expression binding (`{= ... }`) to compute the maximum of both values in the browser. What the ABAP string concatenation produces at runtime:

| ABAP code | UI5 binding result |
|---|---|
| `client->_bind_path( input31 )` | `/INPUT31` (raw path for type binding) |
| `client->_bind( input31 )` | `{/INPUT31}` (full binding for expression) |
| `` `{= Math.max($` && client->_bind( input31 ) && `, $` && client->_bind( input32 ) && `) }` `` | `{= Math.max(${/INPUT31}, ${/INPUT32}) }` |

```abap
CLASS zcl_sample_max_value DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA input31 TYPE i.
    DATA input32 TYPE i.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_max_value IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->tag( `Label`
                          )->a( n = `text` v = `max value of the first two inputs`

                      " UI5 type binding — validates integer input
                      " resolves to: { type: "sap.ui.model.type.Integer", path: "/INPUT31" }
                      )->tag( `Input`
                          )->a( n = `value` v = `{ type : "sap.ui.model.type.Integer",` &&
                                                `  path:"` && client->_bind_path( input31 ) && `" }`
                      )->tag( `Input`
                          )->a( n = `value` v = `{ type : "sap.ui.model.type.Integer",` && |\n| &&
                                                `  path:"` && client->_bind_path( input32 ) && `" }`

                      " Expression binding — computed in the browser
                      " resolves to: {= Math.max(${/INPUT31}, ${/INPUT32}) }
                      )->tag( `Input`
                          )->a( n = `value`   v = `{= Math.max($` && client->_bind( input31 ) && `, $` && client->_bind( input32 ) && `) }`
                          )->a( n = `enabled` b = abap_false ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Conditionally Set Input Field Editability

The `enabled` property uses an expression binding that resolves to `{= 500===${/QUANTITY} }`: the product field is editable only when the quantity equals 500. The comparison needs the `Integer` type on the quantity: a plainly bound `Input` writes text into the model, and `500 === '500'` is false.

```abap
CLASS zcl_sample_editable DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA quantity TYPE i.
    DATA product TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_editable IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->tag( `Label`
                          )->a( n = `text` v = `only enabled when the quantity equals 500`

                      )->tag( `Input`
                          )->a( n = `value` v = `{ type : "sap.ui.model.type.Integer",` &&
                                                `  path:"` && client->_bind_path( quantity ) && `"  }`

                      " enabled resolves to: {= 500===${/QUANTITY} }
                      )->tag( `Input`
                          )->a( n = `value`   v = client->_bind( product )
                          )->a( n = `enabled` v = `{= 500===$` && client->_bind( quantity ) && ` }` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

For the full syntax, see the [UI5 docs on expression binding](https://ui5.sap.com/#/topic/daf6852a04b44d118963968a1239d2c0).

## Enable a Button When the Input Is Complete

`required` on the `Label` shows the red asterisk; it checks nothing. The
button's `enabled` checks the values in the browser. `valueLiveUpdate` writes
every keystroke into the model; without it the button reacts only when the
user leaves the field:

```abap
)->tag( `Label`
    )->a( n = `text`     v = `Name`
    )->a( n = `labelFor` v = `name`
    )->a( n = `required` b = abap_true
)->tag( `Input`
    )->a( n = `id`              v = `name`
    )->a( n = `value`           v = client->_bind( mv_name )
    )->a( n = `valueLiveUpdate` b = abap_true
)->tag( `Button`
    )->a( n = `text`    v = `Save`
    )->a( n = `enabled` v = |\{= ${ client->_bind( mv_name ) } !== '' && ${ client->_bind( mv_quantity ) } > 0 \}|
    )->a( n = `press`   v = client->_event( `SAVE` ) )
```

This is a convenience for the user. The handler still checks the values in
ABAP and marks a wrong field with
[`valueState`](/cookbook/model/binding#validation-with-valuestate).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Expression Binding, Types and Composite Parts | [`Z2UI5_CL_SMP_APP_027`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_027.clas.abap) |

<!-- samples:end -->
