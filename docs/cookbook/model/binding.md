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

`client->_bind( )` shares data between the ABAP code and the UI5 frontend.
There is one binding, and it works **in both directions**: a value changed in
an editable control is written back to the ABAP attribute before the next
event handler runs. Only the paths the user edited are transported back (a
delta), so read-only data costs nothing on the way back.

## Displaying Data
Bind an attribute to a display-only control (e.g. `text`) — nothing is editable
there, so nothing syncs back:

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
The same works for tables, trees and other nested data structures — see
[Tables](/cookbook/model/tables) and [Trees](/cookbook/model/trees).

## Editing Data
Bind an attribute to an editable control (e.g. `input`). After an event, the
framework has already synced the user's changes back to your ABAP attribute:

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

The view is built once, in the `check_on_navigated( )` branch; the `POST`
branch only reads `name`, which the framework has already written back. It
does not call `view_display( )` again: only the data changed. See
[App Structure](/cookbook/event_navigation/life_cycle) for why every app is
shaped this way.

::: warning **Bound Attributes Must Be Public**
`_bind( )` resolves class attributes from outside the app class via dynamic
ASSIGN and sees only the `PUBLIC SECTION`. For a `PROTECTED` or `PRIVATE`
attribute — or a local variable — the framework finds no attribute for the
reference and raises

```
BINDING_ERROR - No class attribute for binding found -
Please check if the bound values are public attributes of your class
```

which reaches the browser as a 500 and is shown in the error dialog. The
compiler cannot catch it (the call takes `TYPE data`).

Declare bound data in `PUBLIC SECTION`. A public attribute that an
interface of the app declares counts as well
([below](#data-references-interface-attributes-namespaces)). See also
[App Structure → Lifecycle Pitfalls](/cookbook/event_navigation/life_cycle#lifecycle-pitfalls).
:::

## Binding to Structures

When the bound attribute is a structure, refer to a field directly with the `-`
component selector. The framework generates one model path per field — the
structure name and the component name, in upper case, joined by `/`:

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

Nested structures follow the same rule recursively (`edit_row-address-city` →
`/EDIT_ROW/ADDRESS/CITY`). Internal tables of structures use one row context per
item — see [Tables](/cookbook/model/tables).

## Data References, Interface Attributes, Namespaces

Three shapes of an attribute bind without extra work.

**A data reference.** `val` (and `tab`) take a reference in place of the
attribute itself, and it is bound as what it points to. So a table typed at
runtime, held in an attribute `TYPE REF TO data`, needs no `ASSIGN` to be
bound:

```abap
" PUBLIC SECTION
DATA mt_rows TYPE STANDARD TABLE OF ts_order WITH EMPTY KEY.
DATA mr_any  TYPE REF TO data.   " a table created at runtime

" in the view
)->a( n = `items` v = client->_bind( REF #( mt_rows ) )
)->a( n = `items` v = client->_bind( mr_any )
```

What it points to still has to be reachable from a public attribute of the
app. A reference that points nowhere yet raises `BINDING_ERROR`.

**An attribute an interface declares.** An app that implements an interface
of its own binds the attributes the interface brings, and so does an object
the app holds through an interface reference:

```abap
client->_bind( zif_my_state~mv_value )
client->_bind( mi_state->mv_value )
```

**A field with a namespace.** A component named `/ABC/FIELD` is bound like any
other, `client->_bind( ms_row-/abc/field )`. In the model the namespace
becomes a level of its own, so the field of a row is read at `ABC/FIELD`.
That matters in a row template whose column names are only known at runtime:
`{/ABC/FIELD}`, the name as it is, would be an absolute path from the model
root. `z2ui5_cl_ui5_view_builder=>component_path( )` returns the path
relative to the row for any column name, and leaves a name without a
namespace unchanged:

```abap
)->tag( `Text`
    )->a( n = `text` v = |\{{ z2ui5_cl_ui5_view_builder=>component_path( lv_name ) }\}| )
```

Pass the name as RTTI writes it, in upper case.

## `_bind( )` Options

`client->_bind( name )` is the whole call in most places. The optional
parameters cover the cases where the default shape of the model is not what
the control needs:

| Parameter | Use it when |
|---|---|
| `path = abap_true` | you need the model path (`/NAME`), not the binding (`{/NAME}`) |
| `tab` / `tab_index` | you bind one cell of an internal table |
| `omit_initial` | initial fields must be left out of the model |
| `omit_initial_paths` | only some initial fields must be left out |
| `json` | the string already contains JSON |
| `switch_default_model` | an OData service is the default model of the view |

### `path`

`path = abap_true` returns the model **path** of the attribute (`/NAME`)
instead of the binding (`{/NAME}`). A binding written as an object needs it:
the `parts:` array or the `path:` entry of a typed binding, and the `rows` of
a `TreeTable`. `_bind_path( )` is the same thing under a readable name, see
[below](#bind-path).

### `tab` and `tab_index`

They bind **one cell** of an internal table. Pass the table as `tab`, the row
number as `tab_index` (starting at 1, the ABAP way), and the component of the
row as `val`:

```abap
client->_bind( val = mt_emp[ 1 ]-name tab = mt_emp tab_index = 1 )   " {/MT_EMP/0/NAME}
```

The table must be a `STANDARD TABLE`. The cell is found by **reference**, so a
copy of the value is refused with `BINDING_ERROR_TAB_CELL_LEVEL`. For a table
that repeats a row template, bind the table itself and keep the fields of the
template relative, as [Tables](/cookbook/model/tables) shows.

### `omit_initial` and `omit_initial_paths`

`omit_initial` leaves **initial** fields out of the model. Without it they are
sent as `""`, `0` or `false`, because an ABAP field always has a value. That
value overrides the default of the UI5 property, and a property with an enum
type rejects the empty string. Set the flag when the rows of a bound template
fill different subsets of the same properties.

`omit_initial_paths` does the same for the listed fields only (column names
in upper case). Use it when the flag for all fields is too coarse: an
`abap_false` that must reach the browser is itself initial, so list the
numeric and enum columns and leave the booleans.

### `json`

The bound string already **contains JSON**. It is put into the model as a
node, not sent as a quoted string. This is for a control property that needs
an object no typed ABAP value can be, such as the manifest of a
`sap.ui.integration` card. It works in one direction only, from ABAP to the
browser. See [Compose the JSON in ABAP](#compose-the-json-in-abap).

### `switch_default_model`

It writes the binding against the named `http` model. That is where the data
of abap2UI5 lives once `view_display( switch_default_model_path = … )` has
made an OData service the default model of the view, see
[Smart Controls](/cookbook/expert_more/smart_controls).

### `_bind_path( )`

`client->_bind_path( val )` is the same call as
`_bind( val = val path = abap_true )` under a name that says what it returns.
It takes one parameter. When a second one is needed (`tab`, `omit_initial`,
`json`), use `_bind( )` with `path = abap_true`.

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

The view declares `xmlns:core="sap.ui.core"`. Leave `change` out when nothing
has to happen at once. A `Select` whose key is empty *shows* its first entry,
but the attribute stays empty: set a default in ABAP, or set `forceSelection`
to `false` so that the field starts blank. `ComboBox` takes the same
attributes, with `selectionChange` as its event. `MultiComboBox` has
`selectedKeys` instead, bound to a `string_table`. A list of more than 100
entries needs a higher [size limit](/cookbook/model/size_limit).

## When a Value Does Not Convert

A value travels back as text and is converted into the ABAP type behind the
binding. Some values are refused:

- text a number cannot hold: `1,250.00` in a packed amount, letters in an
  integer or a `NUMC`
- a date or a time that does not exist
- a text longer than its `c` field
- an edit that gives a table row the unique key of another row
- any value for an attribute declared `READ-ONLY`

Such a value is **skipped, and no exception is raised**. Three things then
hold:

- the attribute keeps its old value, and the roundtrip goes on
- the browser still shows what the user typed, because the model in the
  browser was updated before the request went out
- the skip is recorded in `client->get( )-t_model_skipped`: one row per
  refused value, with the attribute name, the row and field for a table
  cell, and the raw text as it arrived

Read that table at the top of `main( )`, not inside a Save branch: the changed
values travel with whatever roundtrip follows the edit, and the list is per
roundtrip.

```abap
DATA(lt_skipped) = client->get( )-t_model_skipped.
IF lt_skipped IS NOT INITIAL.
  client->message_box_display( |'{ lt_skipped[ 1 ]-value }' does not fit { lt_skipped[ 1 ]-name }| ).
  RETURN.
ENDIF.
```

The errors that *do* stop a roundtrip are the ones about the binding itself:
`BINDING_ERROR` for an attribute `_bind( )` cannot reach, and
`BINDING_ERROR_TAB_CELL_LEVEL` for a cell binding whose row or component does
not exist. Both are listed with their causes in
[Common Failures](/cookbook/troubleshooting/common_failures).

## Data-Type Mapping

ABAP values are serialized to JSON and then read by UI5 controls. The table
shows how each ABAP type travels on the wire and which UI5 binding it pairs
with. Where a control needs an explicit `type:` or formatter, the linked
sections in [Formatter](/cookbook/model/formatter) show the binding string.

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
| `xstring`            | binary — must be base64-encoded in ABAP before binding | `Image`, `FileUploader`, `pdf_viewer`                  | The framework does not auto-encode. Convert with `cl_web_http_utility=>encode_x_base64( )` (or `cl_http_utility=>if_http_utility~encode_x_base64( )` on older releases) — see [PDF](/cookbook/device_capabilities/pdf) and [Upload / Download](/cookbook/device_capabilities/upload_download). |
| structure            | JSON object         | Bind individual fields with `struct-field`             | One model path per field — see [Binding to Structures](#binding-to-structures). |
| internal table       | JSON array          | `Table`, `List`, `Tree`                                | One row context per item — see [Tables](/cookbook/model/tables) and [Trees](/cookbook/model/trees). |

When a value looks wrong, the fix is almost always a UI5-side `type` (e.g.
`sap.ui.model.type.Date`, `sap.ui.model.type.Float`) or an abap2UI5
[Formatter](/cookbook/model/formatter). The shape is always the same: a JSON
binding string with `parts` and `type`, with `_bind_path( )` for the raw model
path:

```abap
)->tag( `Input`
    )->a( n = `value` v = |\{ parts: [ '{ client->_bind_path( amount ) }',|
                       && | '{ client->_bind_path( currency ) }' ],|
                       && | type: 'sap.ui.model.type.Currency' \}|
```

See [Formatter](/cookbook/model/formatter) for the full example with
`formatOptions`, `constraints`, and read-only display variants.

## JSON and the Shape of the Model

The framework writes the model from the ABAP value itself: a structure becomes
an object, a table an array, and every key is the component name in upper case
(`/MS_CHART/BORDER_WIDTH`). There is no hook that renames a key or drops one on
the way out. When a control needs another shape, pick the first row that fits:

| The control needs | Write |
|---|---|
| its own default where a field is initial | `omit_initial = abap_true`, or `omit_initial_paths` for some fields |
| keys in `camelCase` (`borderWidth`) | a control that converts the names itself, or compose the JSON |
| keys no ABAP name can carry (`sap.app`), or one object in one property | compose the JSON and bind it with `json = abap_true` |
| to send a value back to ABAP | a plain field, structure or table, under its upper-case names |

### Leave Initial Fields Out

With `omit_initial` an initial field is left out of the model, and the control
falls back to its own default:

```abap
)->a( n = `config` v = client->_bind( val          = ms_config
                                      omit_initial = abap_true ) )
```

The rows of a table always stay. A row whose fields are all initial arrives
as an empty object, so the row numbers in the browser keep matching the ABAP
table and an edit is written back into the right row.

A `0`, an empty string or `abap_false` cannot be sent this way, because each
of them is initial. Two ways around it:

- `omit_initial_paths` leaves out only the fields it lists - name the numeric
  and enum fields and leave the booleans alone.
- A setting whose default in the control is `true` can be typed as text
  instead of `abap_bool`: `` `true` `` or `` `false` ``, empty for the default.
  Only the empty string is initial, so `` `false` `` reaches the control. The
  controls of [custom-controls](https://github.com/abap2UI5-addons/custom-controls)
  type such settings this way.

### Keys in camelCase

Upper-case keys are what every binding path in abap2UI5 reads
(`{/MS_ROW/NAME}`), so a standard UI5 control never sees the difference. Only
a control that takes a whole configuration object in one property reads the
keys itself - a chart library, a JavaScript widget. The controls of
custom-controls turn `BORDER_WIDTH` into `borderWidth` before they hand the
object on, so bind the structure with `omit_initial` and nothing else. A
custom control of your own does the same in its property setter, or the app
composes the JSON, as below.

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

- The string is parsed on the way out. One that does not parse raises an
  error in the roundtrip instead of reaching the browser as broken JSON. An
  empty string is sent as `null`.
- Escape every value you put into the text: a backslash and a quote as shown,
  and a line break as `\n` when the value can hold one.
  [`Z2UI5_CL_SMPS_APP_489`](https://github.com/abap2UI5/samples-stack/blob/main/src/07/z2ui5_cl_smps_app_489.clas.abap)
  is a complete writer.
- It works in one direction only, from ABAP to the browser. What a control
  changes in such a property stays in the browser and is never written back
  into the attribute.
- It needs a `string` attribute. A structure or a table bound with
  `json = abap_true` is refused when the view is built. On a single cell
  (`tab` / `tab_index`) the flag has no effect - whether a value holds JSON is
  decided on the bind of the table.

### Values That Come Back

Binding in both directions works for the model the framework wrote: a field,
a structure or a table, under upper-case keys. If a control has to send a
value back to ABAP, bind that value as a plain attribute. If it can only
report an object with keys of its own, let it raise an event and read the
argument in the handler - [JSON is built and read by
hand](/resources/deprecations#json-is-built-and-read-by-hand) shows how, and
where that approach ends.

## Validation with `valueState`

A UI5 input shows a check result through two properties: `valueState`
(`None`, `Error`, `Warning`, `Success`, `Information`) and `valueStateText`,
the message under the field. Both are ordinary properties, so the check runs in
ABAP and the result is bound like any other value — no second view, no popup:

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

The `SAVE` branch changes two attributes and returns; the framework pushes the
changed values into the view that is already on screen, and the field turns
red with its text underneath. Clearing the state on success is the app's job
too — a state that is never reset stays red after the user has fixed the
value. For a value that did not reach the attribute, see
[When a Value Does Not Convert](#when-a-value-does-not-convert): a row of
`t_model_skipped` is the input to the same two attributes.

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
