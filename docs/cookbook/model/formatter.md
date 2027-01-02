---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_067
  - z2ui5_cl_smp_app_450
  - z2ui5_cl_smp_app_457
  - z2ui5_cl_smp_app_456
  - z2ui5_cl_smp_app_466
  - z2ui5_cl_smp_app_453
description: UI5 types and formatters in abap2UI5 - the binding-string pattern for currency, digit sequence, date, time, boolean and timestamp values, and the formatter module the framework ships.
---
# Formatter

UI5 types and formatters decide how the browser displays a bound value, such as an amount, a number, a date or a time. A type also parses what the user types.

Write the binding as an object with these entries:
- **`path: '...'`** — the model path of one value
- **`parts: [...]`** — the model paths of several values, e.g. amount and currency
- **`type: '...'`** — the UI5 type, e.g. `sap.ui.model.type.Currency`
- **`formatOptions: {...}`** — optional settings for the output format
- **`constraints: {...}`** — optional checks when user input is parsed

In ABAP:
- Inside a string template (`|...|`), escape the curly braces as `\{` and `\}`.
- [`client->_bind_path( )`](/cookbook/model/binding#bind-path) returns the model path **without quotes**, e.g. `/AMOUNT`. Write `'` or `"` around it. With a backtick UI5 reports a syntax error and renders nothing.

For example, this ABAP code:
```abap
|\{ parts: ['{ client->_bind_path( amount ) }', '{ client->_bind_path( currency ) }'], type: 'sap.ui.model.type.Currency' \}|
```
produces this UI5 binding string at runtime:
```text
{ parts: ['/AMOUNT', '/CURRENCY'], type: 'sap.ui.model.type.Currency' }
```

Each section below shows the minimal binding string for one ABAP type. For complete apps, see the [Working Samples](#working-samples).

## Currency

An amount (`p LENGTH n DECIMALS m`) and its currency code (a character field or `string`) are two `parts` of the type `Currency`. It shows them in the format of the user's locale:

```abap
)->tag( `Input`
    )->a( n = `value` v = |\{ parts: [ '{ client->_bind_path( amount ) }',|
                       && | '{ client->_bind_path( currency ) }' ],|
                       && | type: 'sap.ui.model.type.Currency' \}|
```

Common `formatOptions`:
- `showMeasure: false` — shows only the amount
- `showNumber: false` — shows only the currency (UI5 1.89 and later)
- `preserveDecimals: false` — rounds the amount to the currency's decimals; by default the type keeps any further decimals (UI5 1.89 and later — before, it always rounds)
- `currencyCode: false` — shows the currency symbol (`€`) instead of the ISO code (`EUR`), where the currency has one
- `style: 'short'` — compact notation (`123M`); `'long'` formats a currency the same way

In a table row, name the fields relative to the row: `` `{ parts: [ 'PRICE', 'CURRENCY' ], type: 'sap.ui.model.type.Currency' }` ``.

An emptied `Currency` field is an invalid entry, not `0`: UI5 marks it, and the attribute keeps the old amount.

Sample [`Z2UI5_CL_SMP_APP_067`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_067.clas.abap) shows the format options side by side.

## Number

Without a type a number shows as it was sent, `1234567.5`. The type `Float` adds
the separators of the user's locale; the two options fix the decimals:

```abap
)->tag( `Input`
    )->a( n = `value` v = |\{ path: '{ client->_bind_path( quantity ) }',|
                       && | type: 'sap.ui.model.type.Float',|
                       && | formatOptions: \{ minFractionDigits: 2, maxFractionDigits: 2 \} \}| )
```

`Integer` shows no thousands separator unless you set
`formatOptions: { groupingEnabled: true }`.

In a table row, use the relative path in a backtick literal, without escaping:
`` `{ path: 'QTY', type: 'sap.ui.model.type.Float' }` ``.

## Digit Sequence

ABAP `n LENGTH n` is sent as a digit string with its leading zeros. The OData `String` type with `isDigitSequence: true` hides them and adds them again on write-back:

```abap
)->tag( `Text`
    )->a( n = `text` v = |\{ path: '{ client->_bind_path( numeric ) }',|
                      && | type: 'sap.ui.model.odata.type.String',|
                      && | constraints: \{ isDigitSequence: true \} \}|
```

## Date

ABAP `d` is sent as `2024-01-15` (an initial date as an empty string), and the framework reads the same format back. Use `sap.ui.model.type.Date` with that format as the `source` pattern:

```abap
)->tag( `DatePicker`
    )->a( n = `value` v = |\{ path: '{ client->_bind_path( mv_date ) }',|
                       && | type: 'sap.ui.model.type.Date',|
                       && | formatOptions: \{ pattern: 'dd.MM.yyyy',|
                       && | source: \{ pattern: 'yyyy-MM-dd' \} \} \}|
```

`source.pattern` is the format of the model value; the outer `pattern` is what the user sees. Leave it out to show the date in the format of the user's locale, which is the [UI5 language](/configuration/setup/logon_language), not the date format of the user master record. In a table row:

```abap
)->tag( `Text`
    )->a( n = `text` v = `{ path: 'VALID_FROM', type: 'sap.ui.model.type.Date',`
                      && ` formatOptions: { source: { pattern: 'yyyy-MM-dd' } } }` )
```

## Time

ABAP `t` is sent as `12:30:00` (an initial time as an empty string). Use `sap.ui.model.type.Time` in the same way:

```abap
)->tag( `TimePicker`
    )->a( n = `value` v = |\{ path: '{ client->_bind_path( mv_time ) }',|
                       && | type: 'sap.ui.model.type.Time',|
                       && | formatOptions: \{ pattern: 'HH:mm',|
                       && | source: \{ pattern: 'HH:mm:ss' \} \} \}|
```

## Boolean

**A boolean needs no formatter.** The framework sends the boolean ABAP types as
JSON `true` / `false` and converts them back:

```abap
)->tag( `CheckBox`
    )->a( n = `selected` v = client->_bind( mv_flag ) )
```

In a row template, relative to the row:

```abap
)->tag( `CheckBox`
    )->a( n = `selected` v = `{CHECKBOX}` )
```

::: warning It is the TYPE that decides, not the value
`abap_bool`, `abap_boolean`, `xsdboolean`, `flag` and `xfeld` become a JSON
boolean. A flag declared as `c LENGTH 1` is sent as the **string** `"X"`, and a
`CheckBox` bound to it stays unchecked. Declare the attribute as `abap_bool`.
:::

An expression binding (`{= ${/MV_FLAG} === 'X' }`) does not work for an
`abap_bool`: the browser receives `true`, not `X`, and an expression cannot
write back.

::: tip A boolean written into the view is a different question
To write an ABAP boolean into the view as a fixed value, use the parameter `b`:
`)->a( n = `visible` b = flag )`. With `v = xsdbool( … )` the attribute is the
string `X` or empty, and only the text `true` counts as true in UI5: 1.71
renders the control **hidden**, a newer release logs `X` as invalid and keeps
the default of the property. `v = flag` does not compile. The linter rule
[`unconverted-abap-boolean`](/advanced/linter) reports it.
:::

## Timestamp

`timestamp` and `timestampl` are sent as an ISO string in UTC, `2024-01-15T12:30:00Z` (`timestampl` with its fraction), and the framework reads that format back. For display in a property that takes a `Date` object, use [`Formatter.DateCreateObject`](#the-formatters-abap2ui5-ships). For an editable value there are two ways:

**Split in ABAP** — bind a `d` and a `t` attribute as under [Date](#date) and [Time](#time), and combine them after the event. Simplest when the view has two fields anyway.

**Send as string with a source pattern** — convert to a `string` attribute in the format `yyyyMMddHHmmss`, then bind it with `sap.ui.model.type.DateTime`:
```abap
)->tag( `DateTimePicker`
    )->a( n = `value` v = |\{ path: '{ client->_bind_path( mv_ts_string ) }',|
                       && | type: 'sap.ui.model.type.DateTime',|
                       && | formatOptions: \{ pattern: 'yyyy-MM-dd HH:mm:ss',|
                       && | source: \{ pattern: 'yyyyMMddHHmmss' \} \} \}|
```
For a `timestamp`, `|{ timestamp }|` yields these 14 digits. They are UTC, and the picker shows them unconverted. For the user's time zone, build the string from a local date and time.

## The formatters abap2UI5 ships

Some properties take a **JavaScript `Date` object**, for example
`dateValue`, `minDate` and `maxDate` of a `DatePicker`, or `startDate` of a
`CalendarAppointment`. JSON has no
date type, so the framework ships the formatter module
`z2ui5/model/formatter`, which also has one helper for icons in a text. It works
from UI5 1.71 on. What it replaced is on
[Deprecations](/resources/deprecations#the-z2ui5-frontend-global).

Load it once on the view root with `core:require`. The view must declare
`xmlns:core` = `sap.ui.core`. Then name a helper in the binding string:

```abap
view->a( n = `core:require` v = `{Formatter: 'z2ui5/model/formatter'}` ).

...

)->tag( `DatePicker`
    )->a( n = `dateValue` v = |\{ path: '{ client->_bind_path( mv_date ) }',|
                           && | formatter: 'Formatter.DateCreateObject' \}|
```

A binding with a formatter is **read-only** in UI5: the date the user picks in
this `DatePicker` does not reach `mv_date`. For an editable date bind `value`
with a type, as under [Date](#date).

| Helper | Takes | Returns |
|---|---|---|
| `DateAbapDateToDateObject` | an ABAP date: a `d` attribute (`2024-01-15`) or an eight-digit string (`20240115`) | a `Date` at midnight local time |
| `DateAbapDateTimeToDateObject` | the same date and a time — a `t` attribute (`12:30:00`) or a six-digit string (`123000`) — as two `parts` (the time may be omitted → midnight) | a `Date` with the time applied |
| `DateCreateObject` | a `d` attribute (`2024-01-15`), or anything else the JS `Date` constructor parses (a `timestamp` or `utclong` attribute) | a `Date`; for a `d` attribute at midnight local time |
| `expandInlineIcons` | a formatted-text string carrying `%%icon:sap-icon://<name>%%` placeholders | the same text with the theme's icon glyphs inlined — for a `MessageStrip` text |

The date helpers return `null`, never an `Invalid Date`, for an **initial or
empty** value, for a day the calendar does not have (`20240230`) and for a
string that is no date. UI5 reads `null` as "no date", so an optional date field
stays empty.

A helper of your own goes into your own module, loaded with `core:require` in
the same way. For complete apps see `Z2UI5_CL_SMP_APP_457` (`DatePicker`) and
`Z2UI5_CL_SMP_APP_456` (`PlanningCalendar`) under
[Working Samples](#working-samples).

## Full Worked Example

An editable amount with its currency, the same amount without the currency code,
and a number without its leading zeros:

```abap
CLASS zcl_sample_currency DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA amount   TYPE p LENGTH 14 DECIMALS 3.
    DATA currency TYPE string.
    DATA numeric  TYPE n LENGTH 12.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_currency IMPLEMENTATION.

  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      " the branch runs again on every return, so set the values only once
      IF currency IS INITIAL.
        numeric  = `000000000012`.
        amount   = `123456789.123`.
        currency = `USD`.
      ENDIF.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `abap2UI5 - Currency Format`

                  )->tag( `Input`
                      )->a( n = `value` v = |\{ parts: [ '{ client->_bind_path( amount ) }',|
                                         && | '{ client->_bind_path( currency ) }' ],|
                                         && | type: 'sap.ui.model.type.Currency' \}|
                  )->tag( `Text`
                      )->a( n = `text` v = |\{ parts: [ '{ client->_bind_path( amount ) }',|
                                        && | '{ client->_bind_path( currency ) }' ],|
                                        && | type: 'sap.ui.model.type.Currency',|
                                        && | formatOptions: \{ showMeasure: false \} \}|
                  )->tag( `Text`
                      )->a( n = `text` v = |\{ path: '{ client->_bind_path( numeric ) }',|
                                        && | type: 'sap.ui.model.odata.type.String',|
                                        && | constraints: \{ isDigitSequence: true \} \}|
                  )->tag( `Button`
                      )->a( n = `text`  v = `send`
                      )->a( n = `press` v = client->_event( `BUTTON` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `BUTTON` ).
      " the edited values travel to the server and come back, and every
      " formatter renders them again from the model
      client->message_toast_display( |Amount { amount }, currency { currency }| ).
    ENDIF.

  ENDMETHOD.

ENDCLASS.
```

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Currency Amounts (sap.ui.model.type.Currency) | [`Z2UI5_CL_SMP_APP_067`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_067.clas.abap) |
| ABAP Date and Time Strings (DATS/TIMS) | [`Z2UI5_CL_SMP_APP_450`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_450.clas.abap) |
| Date Object for the DatePicker | [`Z2UI5_CL_SMP_APP_457`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_457.clas.abap) |
| Date Objects for the PlanningCalendar | [`Z2UI5_CL_SMP_APP_456`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_456.clas.abap) |
| Inline Icons in a Text | [`Z2UI5_CL_SMP_APP_466`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_466.clas.abap) |
| When Not to Use One: Compute in ABAP | [`Z2UI5_CL_SMP_APP_453`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_453.clas.abap) |

<!-- samples:end -->
