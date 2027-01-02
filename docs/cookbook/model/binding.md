---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_494
  - z2ui5_cl_smp_app_047
  - z2ui5_cl_smp_app_166
  - z2ui5_cl_smp_app_144
  - z2ui5_cl_smp_app_061
description: Data binding in abap2UI5 - client->_bind( ) shares ABAP variables with the UI5 view, for displaying and editing data, binding to structures, data references, interface attributes and fields with a namespace, and the data-type mapping.
---
# Binding

`client->_bind( )` connects a public attribute of the app to a UI5 control.
The binding works **in both directions**: a value changed in an editable
control is written back to the attribute before `main( )` runs for the next
event. Only the values the user edited are sent back. With the option
[`json`](#json) nothing is written back.

## Displaying Data
Bind an attribute to a property of a display control such as `Text`:

```abap
CLASS zcl_app_hello_world DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA name TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_app_hello_world IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      name = `World`.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `abap2UI5 - Hello World`

                  )->tag( `Text`
                      )->a( n = `text` v = `My Text`
                  )->tag( `Text`
                      )->a( n = `text` v = client->_bind( name ) ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```
For internal tables and hierarchies, see [Tables](/cookbook/model/tables) and
[Trees](/cookbook/model/trees).

## Editing Data
Bind an attribute to an editable control such as `Input`. When `main( )` runs
for an event, the attribute already holds what the user typed:

![The attribute is bound, appears as a path in the view and the model, the Input shows it, and what the user types travels back into the attribute before main( ) runs](/cookbook/model/bound-value.svg)

The picture binds `quantity`, the class below binds `name` the same way:

```abap
CLASS zcl_app_hello_world DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA name TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_app_hello_world IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `abap2UI5 - Hello World`

                  )->tag( `Text`
                      )->a( n = `text` v = `Enter your name`
                  )->tag( `Input`
                      )->a( n = `value` v = client->_bind( name )
                  )->tag( `Button`
                      )->a( n = `text`  v = `post`
                      )->a( n = `press` v = client->_event( `POST` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `POST` ).
      client->message_box_display( |Your name is { name }.| ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

The `POST` branch does not call `view_display( )`: only data changed, and
changed data reaches the view on its own. See
[App Structure](/cookbook/event_navigation/life_cycle) for the branches of
`main( )`.

::: warning **Bound Attributes Must Be Public**
`_bind( )` sees only the `PUBLIC SECTION` of the app. For a `PROTECTED` or
`PRIVATE` attribute, or a local variable, it raises

```
BINDING_ERROR - No class attribute for binding found -
Please check if the bound values are public attributes of your class
```

The browser receives HTTP status 500 and shows the text in the error dialog.
The syntax check does not find the mistake.

A public attribute that an interface of the app declares can be bound as well
([below](#data-references-interface-attributes-namespaces)). See also
[App Structure → Lifecycle Pitfalls](/cookbook/event_navigation/life_cycle#lifecycle-pitfalls).
:::

## Binding to Structures

Bind a field of a structure with the `-` component selector. Its model path is
the structure name and the component name, in upper case, joined by `/`:

```abap
TYPES: BEGIN OF ts_order,
         customer TYPE string,
         material TYPE string,
         quantity TYPE i,
       END OF ts_order.

DATA edit_row TYPE ts_order.

...

)->tag( `Input`
    )->a( n = `value` v = client->_bind( edit_row-customer )   " resolves to {/EDIT_ROW/CUSTOMER}
)->tag( `Input`
    )->a( n = `value` v = client->_bind( edit_row-material )
)->tag( `Input`
    )->a( n = `value` v = client->_bind( edit_row-quantity )
```

Nested structures follow the same rule (`edit_row-address-city` →
`/EDIT_ROW/ADDRESS/CITY`).

## Data References, Interface Attributes, Namespaces

These attributes can be bound directly, too.

**A data reference.** `val` and `tab` also take a reference, and bind what it
points to. A table typed at runtime, held in an attribute `TYPE REF TO data`,
needs no `ASSIGN`:

```abap
" PUBLIC SECTION
DATA mt_rows TYPE STANDARD TABLE OF ts_order WITH EMPTY KEY.
DATA mr_any  TYPE REF TO data.   " a table created at runtime

" in the view
)->a( n = `items` v = client->_bind( REF #( mt_rows ) )
)->a( n = `items` v = client->_bind( mr_any )
```

The data must be reachable from a public attribute of the app. An unbound
reference raises `BINDING_ERROR`.

**An attribute an interface declares** (from abap2UI5 1.151.0 on). The app
implements the interface, or holds an object through an interface reference:

```abap
client->_bind( zif_my_state~mv_value )
client->_bind( mi_state->mv_value )
```

**A field with a namespace** (from abap2UI5 1.151.0 on). A component named
`/ABC/FIELD` is bound like any other: `client->_bind( ms_row-/abc/field )`. In
a row template write `{ABC/FIELD}`, without the leading slash: `{/ABC/FIELD}`
is an absolute path from the model root.

For column names known only at runtime,
`z2ui5_cl_ui5_view_builder=>component_path( )` returns the path relative to
the row. A name without a namespace comes back unchanged:

```abap
)->tag( `Text`
    )->a( n = `text` v = |\{{ z2ui5_cl_ui5_view_builder=>component_path( lv_name ) }\}| )
```

Pass the name as RTTI writes it, in upper case.

## `_bind( )` Options

Most calls pass only the attribute: `client->_bind( name )`. The optional
parameters:

| Parameter | Use it when |
|---|---|
| `path = abap_true` | you need the model path (`/NAME`), not the binding (`{/NAME}`) |
| `tab` / `tab_index` | you bind one cell of an internal table |
| `omit_initial` | initial fields must be left out of the model |
| `omit_initial_paths` | only some initial fields must be left out |
| `json` | the string already contains JSON |
| `switch_default_model` | an OData service is the default model of the view |

### `path`

A binding written as an object needs the model path: the `parts:` array or the
`path:` entry of a typed binding, and the `rows` of a `TreeTable`. The short
form is [`_bind_path( )`](#bind-path).

### `tab` and `tab_index`

They bind **one cell** of an internal table. Pass the table as `tab`, the row
number as `tab_index` (starting at 1), and the component of the row as `val`:

```abap
client->_bind( val = mt_emp[ 1 ]-name tab = mt_emp tab_index = 1 )   " {/MT_EMP/0/NAME}
```

The table must be a `STANDARD TABLE`, and the row must exist when the view is
built. The cell is found by **reference**: a copy of the value is refused with
`BINDING_ERROR_TAB_CELL_LEVEL`. To repeat a row template, bind the table itself,
see [Tables](/cookbook/model/tables).

### `omit_initial` and `omit_initial_paths`

`omit_initial` leaves **initial** fields out of the model. Without it they are
sent as `""`, `0` or `false`. That value overrides the default of the UI5
property, and a property with an enum type rejects the empty string. Set the
flag when the rows of a bound template fill different subsets of the same
properties.

`omit_initial_paths` does the same for the listed fields only. Use it when an
initial value must reach the browser, for example an `abap_false`: list the
numeric and enum columns, and do not list the booleans. It takes the column
names in upper case:

```abap
client->_bind( val = mt_items omit_initial_paths = VALUE #( ( `WIDTH` ) ( `STATE` ) ) )
```

See also [Leave Initial Fields Out](#leave-initial-fields-out).

### `json`

The bound string already **contains JSON** and is put into the model as a node,
not as a quoted string. Nothing is written back to ABAP. See
[Compose the JSON in ABAP](#compose-the-json-in-abap).

### `switch_default_model`

`view_display( switch_default_model_path = … )` makes an OData service the
default model of the view. The data of the app is then in the model named
`http`, and this flag makes the binding read from there. See
[Smart Controls](/cookbook/expert_more/smart_controls).

### `_bind_path( )`

`client->_bind_path( val )` is the same as
`_bind( val = val path = abap_true )`. It has no other parameter. To combine the
path with `tab`, `omit_initial` or another option, use `_bind( )`.

```abap
)->a( n = `value` v = |\{ path: '{ client->_bind_path( amount ) }', type: 'sap.ui.model.type.Float' \}|
```

## Filling a Dropdown

Bind `items` to the table of choices and `selectedKey` to the attribute that
holds the chosen key:

```abap
)->ele( `Select`
    )->a( n = `items`       v = client->_bind( mt_countries )
    )->a( n = `selectedKey` v = client->_bind( mv_country )
    )->a( n = `change`      v = client->_event( `COUNTRY` )
    )->tag( n = `Item` ns = `core`
        )->a( n = `key`  v = `{CODE}`
        )->a( n = `text` v = `{NAME}` )
```

The view declares `xmlns:core="sap.ui.core"`.

- Leave `change` out when nothing has to happen at once.
- A `Select` whose key is empty *shows* its first entry, but the attribute
  stays empty. Set a default in ABAP, or set `forceSelection` to `false` so
  that the field starts blank.
- `ComboBox` takes the same attributes; its event is `selectionChange`.
- `MultiComboBox` has `selectedKeys` instead, bound to a `string_table`.
- More than 100 entries need a higher [size limit](/cookbook/model/size_limit).

Every other list of children works the same way: bind the aggregation and put
one template into it, for example `pages` of a `Carousel`:

```abap
)->ele( `Carousel`
    )->a( n = `pages` v = client->_bind( mt_tab )
    )->ele( `pages`
        )->tag( `Text`
            )->a( n = `text` v = `{TITLE}` )
```

## Radio Buttons

Bind `selectedIndex` of a `RadioButtonGroup` to an attribute of type `i`. It
counts from 0:

```abap
)->ele( `RadioButtonGroup`
    )->a( n = `selectedIndex` v = client->_bind( mv_order )
    )->tag( `RadioButton`
        )->a( n = `text` v = `By airline`
    )->tag( `RadioButton`
        )->a( n = `text` v = `By price`
)->end(
```

For one flag per button, as in a classic report, give the `RadioButton`s the
same `groupName` and bind `selected` of each to its own `abap_bool`.

## When a Value Does Not Convert

A value from the browser is converted into the ABAP type of the attribute. A
binding with a UI5 `type` checks before that, in the browser, see
[below](#a-binding-with-a-ui5-type). These values are refused in ABAP:

- text a number cannot hold: `1,250.00` in a packed amount, letters in an
  integer or a `NUMC`
- a date or a time that does not exist
- a text longer than its `c` field
- an edit that gives a table row the unique key of another row
- any value for an attribute declared `READ-ONLY`

Such a value is **skipped, and no exception is raised**:

- the attribute keeps its old value, and the roundtrip goes on
- the browser still shows what the user typed, until the handler changes a bound
  attribute: then the field shows the **old** value again, so quote the refused
  text in the message
- `client->get( )-t_model_skipped` has one row per refused value: `name` of
  the attribute, `row` and `field` of a table cell, and the raw text in `value`

Read that table at the top of `main( )`, not in a Save branch: a changed value
travels with the next roundtrip after the edit, whichever event that is, and the
list covers one roundtrip only.

```abap
DATA(lt_skipped) = client->get( )-t_model_skipped.
IF lt_skipped IS NOT INITIAL.
  client->message_box_display( |'{ lt_skipped[ 1 ]-value }' does not fit { lt_skipped[ 1 ]-name }| ).
  RETURN.
ENDIF.
```

Errors in the binding itself do stop the roundtrip: `BINDING_ERROR` for an
attribute `_bind( )` cannot reach, and `BINDING_ERROR_TAB_CELL_LEVEL` for a cell
binding whose row or component does not exist. For their causes see
[Common Failures](/cookbook/troubleshooting/common_failures).

### A Binding with a UI5 Type

A binding with a UI5 `type`, such as every one on
[Formatter](/cookbook/model/formatter), is checked in the browser first. An
entry the type cannot read turns the field red with UI5's own message, and the
value stays in the browser: the event still reaches `main( )`, the attribute
holds the **old** value, and `t_model_skipped` is empty. A Save without a check
posts the old value.

UI5 collects these messages in the model `message`, which every view has. Send
their number with the event and refuse the save in ABAP:

```abap
)->tag( `Input`
    )->a( n = `value` v = |\{ path: '{ client->_bind_path( mv_amount ) }', type: 'sap.ui.model.type.Integer' \}|
)->tag( `Button`
    )->a( n = `text`  v = `Save`
    )->a( n = `press` v = client->_event( val = `SAVE` arg = `${message>/}.length` ) )
```

```abap
ELSEIF client->check_on_event( `SAVE` ).
  IF client->get_event_arg( ) <> `0`.
    client->message_toast_display( `Correct the marked fields first` ).
    RETURN.
  ENDIF.
```

To disable the button instead, bind its `enabled` to
`` `{= ${message>/}.length === 0 }` ``.

Make this check **before** you reset a `valueState` of your own. Setting a bound
`valueState` back to `None` also removes the red mark UI5 put on the field. The
check works in a popup too, and closing the popup clears the messages of its
fields.

## Data-Type Mapping

How each ABAP type is sent, and which UI5 binding it pairs with. The linked
sections in [Formatter](/cookbook/model/formatter) show the binding strings.

| ABAP type            | On the wire        | Typical UI5 use                                        | Notes                                                                |
| -------------------- | ------------------ | ------------------------------------------------------ | -------------------------------------------------------------------- |
| `string`, `c LENGTH n` | JSON string        | `Input`, `Text`                                        | Works without a formatter.                                           |
| `i`, `int8`, `b`, `s` | JSON number       | `Input type="Number"`, `Text`                          | An `Input` sends text; the framework converts it into the type of the attribute — see [When a Value Does Not Convert](#when-a-value-does-not-convert). An `int8` with more than 15 significant digits is sent as a JSON string, because a JavaScript number would round it. |
| `p LENGTH n DECIMALS m`, `decfloat16`, `decfloat34` | JSON number | `Input`, `Text` + `sap.ui.model.type.Float`/`Currency` | The decimals travel as written (`1234.56`), no rounding through a binary float. A value with more than 15 significant digits is sent as a JSON string, so the browser does not round it either. Locale formatting needs an explicit type — see [Currency](/cookbook/model/formatter#currency). |
| `f` (binary float)   | JSON number        | `Input`, `Text` + `sap.ui.model.type.Float`            | Binary float — prefer `p` or `decfloat34` for monetary values to avoid rounding drift. |
| `n LENGTH n`         | JSON string of digits | `Input` + `sap.ui.model.odata.type.String` with `isDigitSequence: true` | Without the constraint, leading zeros render literally — see [Digit Sequence](/cookbook/model/formatter#digit-sequence). |
| `d`                  | ISO date string `2024-01-15` (initial: `""`) | `DatePicker` + `sap.ui.model.type.Date`             | Give the type a `yyyy-MM-dd` source pattern for explicit locale or pattern control. See [Date](/cookbook/model/formatter#date). |
| `t`                  | time string `12:30:00` (initial: `""`) | `TimePicker` + `sap.ui.model.type.Time`                | Same pattern as `d`, source pattern `HH:mm:ss` — see [Time](/cookbook/model/formatter#time).    |
| `abap_bool` (`X`/` `) | JSON `true` / `false` | `CheckBox`, `Switch` — bind it directly | The framework maps the boolean ABAP types to a JSON boolean and back, so no expression and no formatter is needed. A flag typed `c LENGTH 1` instead is just a string — see [Boolean](/cookbook/model/formatter#boolean). |
| `timestamp`, `timestampl` | JSON string, ISO in UTC (`2024-01-15T12:30:00Z`, initial: `0000-00-00T00:00:00Z`, for `timestampl` `0000-00-00T00:00:00.0Z`) | `DateTimePicker` + `Formatter.DateCreateObject` or a type with a source pattern | The `Z` marks UTC — see [Timestamp](/cookbook/model/formatter#timestamp). |
| `utclong` | JSON string, ISO in UTC with seven fraction digits (`2026-08-21T14:00:00.0000000Z`) | `DateTimePicker` + `Formatter.DateCreateObject` | Like `timestamp`, it arrives in a shape `new Date( )` parses — see [The formatters abap2UI5 ships](/cookbook/model/formatter#the-formatters-abap2ui5-ships). |
| `xstring`            | binary — must be base64-encoded in ABAP before binding | `Image`, `FileUploader`, `HTML` (PDF)                  | The framework does not auto-encode. Convert with `cl_web_http_utility=>encode_x_base64( )` (or `cl_http_utility=>if_http_utility~encode_x_base64( )` on older releases) — see [PDF](/cookbook/device_capabilities/pdf) and [Upload / Download](/cookbook/device_capabilities/upload_download). |
| structure            | JSON object         | Bind individual fields with `struct-field`             | One model path per field — see [Binding to Structures](#binding-to-structures). |
| internal table       | JSON array          | `Table`, `List`, `Tree`                                | One row context per item — see [Tables](/cookbook/model/tables) and [Trees](/cookbook/model/trees). |

When a value looks wrong in the browser, give the binding a UI5 `type` or a
formatter. [Formatter](/cookbook/model/formatter) has the binding string for
each ABAP type.

## JSON and the Shape of the Model

A structure becomes an object, a table an array, and every key is the component
name in upper case (`/MS_CHART/BORDER_WIDTH`). Keys cannot be renamed. When a
control needs another shape, pick the first row that fits:

| The control needs | Write |
|---|---|
| its own default where a field is initial | `omit_initial = abap_true`, or `omit_initial_paths` for some fields |
| keys in `camelCase` (`borderWidth`) | a control that converts the names itself, or compose the JSON |
| keys no ABAP name can carry (`sap.app`), or one object in one property | compose the JSON and bind it with `json = abap_true` |
| to send a value back to ABAP | a plain field, structure or table, under its upper-case names |

### Leave Initial Fields Out

With `omit_initial` the control uses its own default for an initial field:

```abap
)->a( n = `config` v = client->_bind( val          = ms_config
                                      omit_initial = abap_true ) )
```

The rows of a table always stay: a row whose fields are all initial arrives as
an empty object, so an edit is still written back into the right row.

A `0`, an empty string or `abap_false` cannot be sent this way, because each
of them is initial. Two ways around it:

- Use [`omit_initial_paths`](#omit-initial-and-omit-initial-paths) and do not
  list the fields whose initial value must be sent.
- A setting whose default in the control is `true` can be typed as text
  instead of `abap_bool`: `` `true` `` or `` `false` ``, empty for the default.
  Only the empty string is initial, so `` `false` `` reaches the control. The
  controls of [custom-controls](https://github.com/abap2UI5-addons/custom-controls)
  type such settings this way.

### Keys in camelCase

Only a control that takes a whole configuration object in one property reads
the keys itself, such as a chart library or a JavaScript widget. Three ways to
give it `camelCase` keys:

- The controls of custom-controls turn `BORDER_WIDTH` into `borderWidth`
  themselves: bind the structure with `omit_initial`.
- A custom control of your own converts the names in its property setter.
- The app composes the JSON, as below.

### Compose the JSON in ABAP

When the keys cannot be ABAP names at all, or a property must receive an
object in one piece, keep the JSON in a `string` attribute and bind it with
`json = abap_true`. The manifest of a `sap.ui.integration` card is the typical
case: its keys are `sap.app` and `sap.card`, and UI5 reads a manifest that
arrives as a string as a URL.

```abap
" PUBLIC SECTION
DATA mv_manifest TYPE string.

" in main( ), before the view is built - escape what the user can type
DATA(lv_title) = replace( val  = replace( val = mv_title sub = `\` with = `\\` occ = 0 )
                          sub  = `"`
                          with = `\"`
                          occ  = 0 ).
mv_manifest = |\{"sap.app":\{"id":"my.card","type":"card"\},|
           && |"sap.card":\{"type":"List","header":\{"title":"{ lv_title }"\}\}\}|.

" in the view
)->a( n = `manifest` v = client->_bind( val = mv_manifest json = abap_true ) )
```

What the flag does and does not do:

- The string is parsed in ABAP. One that is not valid JSON raises an error in
  the roundtrip. An empty string is sent as `null`.
- Escape every value you put into the text: a backslash and a quote as shown,
  and a line break as `\n` when the value can hold one.
  [`Z2UI5_CL_SMPS_APP_489`](https://github.com/abap2UI5/samples-stack/blob/main/src/07/z2ui5_cl_smps_app_489.clas.abap)
  is a complete writer.
- What a control changes in such a property stays in the browser and is never
  written back into the attribute.
- It needs a `string` attribute. A structure or a table bound with
  `json = abap_true` is refused when the view is built. On a single cell
  (`tab` / `tab_index`) the flag has no effect.

### Values That Come Back

A value that a control has to send back to ABAP needs a plain binding: a field,
a structure or a table, under upper-case keys. If the control can only report
an object with keys of its own, let it raise an event and read the argument in
the handler. [JSON is built and read by
hand](/resources/deprecations#json-is-built-and-read-by-hand) shows how, and
the limits of that approach.

## Validation with `valueState`

A UI5 input shows a check result through two properties: `valueState`
(`None`, `Error`, `Warning`, `Success`, `Information`) and `valueStateText`,
the message under the field. Bind both and set them in ABAP:

```abap
CLASS zcl_sample_validation DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    DATA mv_quantity   TYPE i.
    DATA mv_state      TYPE string VALUE `None`.
    DATA mv_state_text TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_validation IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Validation`

                  )->tag( `Label`
                      )->a( n = `text` v = `Quantity (1 to 100)`
                  )->tag( `Input`
                      )->a( n = `type`           v = `Number`
                      )->a( n = `value`          v = client->_bind( mv_quantity )
                      )->a( n = `valueState`     v = client->_bind( mv_state )
                      )->a( n = `valueStateText` v = client->_bind( mv_state_text )
                  )->tag( `Button`
                      )->a( n = `text`  v = `Save`
                      )->a( n = `press` v = client->_event( `SAVE` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `SAVE` ).

      IF mv_quantity < 1 OR mv_quantity > 100.
        mv_state      = `Error`.
        mv_state_text = `Enter a quantity between 1 and 100`.
      ELSE.
        mv_state      = `None`.
        mv_state_text = ``.
        client->message_toast_display( `saved` ).
      ENDIF.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

Reset the state on success, as the `ELSE` branch does. Otherwise the field stays
red after the user has fixed the value.

In a form, keep one `state` / `text` pair per field in a public structure, and
set every `state` to `None` before the form opens and before each check. In a
popup, return without `popup_destroy( )` when a check fails: the dialog stays
open and shows the messages. `required` on the `Label` only draws the asterisk.

Values that do not fit the ABAP type never reach this check. Set the same two
attributes from `t_model_skipped`, see
[When a Value Does Not Convert](#when-a-value-does-not-convert).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basics II — Data Binding: Input and Button | [`Z2UI5_CL_SMP_APP_494`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_494.clas.abap) |
| Types for Integer, Decimal, Date and Time | [`Z2UI5_CL_SMP_APP_047`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_047.clas.abap) |
| Structure Fields and INCLUDEs | [`Z2UI5_CL_SMP_APP_166`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_166.clas.abap) |
| Single Table Cell (tab_index) | [`Z2UI5_CL_SMP_APP_144`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_144.clas.abap) |
| Dynamic Table Typed at Runtime (RTTI) | [`Z2UI5_CL_SMP_APP_061`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_061.clas.abap) |

<!-- samples:end -->
