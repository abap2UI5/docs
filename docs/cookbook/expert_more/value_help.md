---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_009
  - z2ui5_cl_smp_app_078
description: Value help in abap2UI5 - type-ahead suggestions on an Input, a selection popup built with popup_display, a DDIC search help, and a separate app for anything bigger.
---
# Value Help

Value help (the ABAP **F4** input help) lets users pick a value from a list instead of typing it. Pick the variant by the task:

| Task | Variant |
|---|---|
| Type-ahead from a short list | [Suggestions on the Input](#suggestions-on-the-input) |
| Pick one row in a dialog | [Selection Popup](#selection-popup) |
| Enter several values | [Several Values: `MultiInput`](#several-values-multiinput) |
| Use an existing search help from `SE11` | [DDIC Search Help](#ddic-search-help) |
| Filter bar, ranges, many columns | [Custom Dialog](#custom-dialog) |

A bound list without `growing` shows at most 100 rows by default, in the suggestions and in the dialog: see [More than 100 Rows](/cookbook/model/size_limit).

## Suggestions on the Input

Type-ahead from a bound list, without a roundtrip per keystroke. Bind the `suggestionItems` aggregation to an internal table and pick the columns in its item template:

```abap
" PUBLIC SECTION of the app class - _bind( ) reaches public attributes only
TYPES: BEGIN OF ty_country,
         code TYPE c LENGTH 3,
         name TYPE string,
       END OF ty_country.
DATA mt_countries TYPE STANDARD TABLE OF ty_country WITH EMPTY KEY.
DATA mv_country   TYPE string.

" in main( )
mt_countries = VALUE #( ( code = `DE` name = `Germany` )
                        ( code = `FR` name = `France`  )
                        ( code = `IT` name = `Italy`   ) ).

DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
    )->ele( n = `View` ns = `mvc`
        )->a( n = `xmlns`      v = `sap.m`
        )->a( n = `xmlns:mvc`  v = `sap.ui.core.mvc`
        )->a( n = `xmlns:core` v = `sap.ui.core`

        )->ele( `Page`
            )->ele( `Input`
                )->a( n = `value`           v = client->_bind( mv_country )
                )->a( n = `suggestionItems` v = client->_bind( mt_countries )
                )->a( n = `showSuggestion`  b = abap_true

                )->ele( `suggestionItems`
                    )->tag( n = `ListItem` ns = `core`
                        )->a( n = `text`           v = `{CODE}`
                        )->a( n = `additionalText` v = `{NAME}` ).

client->view_display( view->stringify( ) ).
```

### Suggestions from a Large Table

Search in ABAP on each keystroke and send only the hits. With `filterSuggests`
off, UI5 does not filter the hits again, so a match in the middle of a word or in
another column stays:

```abap
)->ele( `Input`
    )->a( n = `value`           v = client->_bind( mv_country )
    )->a( n = `showSuggestion`  b = abap_true
    )->a( n = `filterSuggests`  b = abap_false
    )->a( n = `suggestionItems` v = client->_bind( mt_hits )
    )->a( n = `suggest`         v = client->_event(
                                      val    = `SUGGEST`
                                      arg    = `${$parameters>/suggestValue}`
                                      s_ctrl = VALUE #( check_queue_last = abap_true
                                                        check_no_busy    = abap_true ) )
```

On `SUGGEST`, refill `mt_hits` from `client->get_event_arg( )`, with a limit such
as `UP TO 50 ROWS`. What the two flags do is on
[Keystroke Events](/configuration/performance#keystroke-events).

## Selection Popup

Open a popup with the candidates and let the press event write the chosen value
back. The popup is a second view of the same class, so no navigation is needed:

```abap
CLASS zcl_sample_f4 DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    TYPES:
      BEGIN OF ty_s_carrier,
        carrid   TYPE c LENGTH 3,
        carrname TYPE c LENGTH 20,
      END OF ty_s_carrier.

    DATA mv_carrid   TYPE string.
    DATA mt_carriers TYPE STANDARD TABLE OF ty_s_carrier WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_f4 IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Value help`

                  )->tag( `Input`
                      )->a( n = `value`            v = client->_bind( mv_carrid )
                      )->a( n = `placeholder`      v = `press the value-help icon`
                      )->a( n = `valueHelpRequest` v = client->_event( `F4` )
                      )->a( n = `showValueHelp`    b = abap_true ).

      client->view_display( view->stringify( ) ).
    ELSEIF client->check_on_event( `F4` ).
      " On a system this is your SELECT:
      "   SELECT carrid, carrname FROM scarr INTO TABLE @mt_carriers.
      mt_carriers = VALUE #( ( carrid = `LH` carrname = `Lufthansa` )
                             ( carrid = `UA` carrname = `United Airlines` )
                             ( carrid = `AA` carrname = `American Airlines` )
                             ( carrid = `SQ` carrname = `Singapore Airlines` ) ).

      DATA(popup) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `FragmentDefinition` ns = `core`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:core` v = `sap.ui.core`

              )->ele( `Dialog`
                  )->a( n = `title` v = `Choose airline`

                  )->ele( `List`
                      )->a( n = `items` v = client->_bind( mt_carriers )

                      )->ele( `items`
                          )->tag( `StandardListItem`
                              )->a( n = `title`       v = `{CARRNAME}`
                              )->a( n = `description` v = `{CARRID}`
                              )->a( n = `type`        v = `Active`
                              )->a( n = `press`       v = client->_event( val = `PICK` arg = `${CARRID}` )
                      )->end(
                  )->end(

                  )->ele( `endButton`
                      )->tag( `Button`
                          )->a( n = `text`  v = `Cancel`
                          )->a( n = `press` v = client->follow_up_action( client->cs_event-popup_close ) ).

      client->popup_display( popup->stringify( ) ).
    ELSEIF client->check_on_event( `PICK` ).
      mv_carrid = client->get_event_arg( ).
      client->popup_destroy( ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

The chosen key travels in the event argument. `type="Active"` makes a
`StandardListItem` pressable: without it the `press` event never fires. The
*Cancel* button closes the popup in the browser, without a roundtrip.

## Several Values: `MultiInput`

A `sap.m.MultiInput` holds several values as tokens. The invisible companion `z2ui5:MultiInputExt` reports every added and removed token to the backend:

```abap
view->tag( n = `MultiInputExt` ns = `z2ui5`
    )->a( n = `MultiInputId`  v = `multi`
    )->a( n = `addedTokens`   v = client->_bind( mt_tokens_added )
    )->a( n = `removedTokens` v = client->_bind( mt_tokens_removed )
    )->a( n = `change`        v = client->_event( `TOKEN_CHANGE` ) ).

view->ele( `MultiInput`
    )->a( n = `id`     v = `multi`
    )->a( n = `tokens` v = client->_bind( mt_token )
    )->ele( `tokens`
        )->tag( `Token`
            )->a( n = `key`  v = `{KEY}`
            )->a( n = `text` v = `{TEXT}` ).
```

- The view declares `xmlns:z2ui5="z2ui5.cc"`; `MultiInputId` is the `id` of the `MultiInput`.
- All three tables have the fields `key` and `text`. On `TOKEN_CHANGE`, apply `mt_tokens_added` and `mt_tokens_removed` to `mt_token` and clear both.
- Typed text always becomes a token. A picked row of a tabular suggestion becomes one when `TokenKeyCell` and `TokenTextCells` name the cells to build it from.
- A click on *Execute* right after typing is lost: the field makes a token when it loses the focus and fires `TOKEN_CHANGE` first. Give the button's event `check_queue_last`, see [Enter in an Input](/cookbook/event_navigation/backend#enter-in-an-input).

## DDIC Search Help

For an existing DDIC search help (`SE11`), the [ui-toolkit](https://github.com/abap2UI5-addons/ui-toolkit) add-on has the popup app `z2ui5_cl_utk_pop_shlp`. It opens the search help by name and returns one search-help parameter (`i_fname`) of the chosen row:

```abap
IF client->check_on_navigated( ).
  IF client->check_on_nav_back( ).
    DATA(popup) = CAST z2ui5_cl_utk_pop_shlp( client->get_app_prev( ) ).
    IF popup->check_confirmed( ).
      mv_language = popup->value_string( ).
    ENDIF.
  ENDIF.
  view_display( ).

ELSEIF client->check_on_event( `F4` ).
  client->nav_app_call( z2ui5_cl_utk_pop_shlp=>factory_by_searchhelp(
      i_searchhelp = `H_T002`
      i_fname      = `SPRAS` ) ).
ENDIF.
```

- **By table field.** `factory( )` takes a table and a field name instead and opens the search help of that field. Its mandatory `i_value` is not used, pass it empty.
- **Start values.** Both factories take `it_init`, a table with the `name` of a search-help parameter and its `value`.
- **Row limit.** The popup reads at most 50 rows. Set its attribute `mv_rows` before the `nav_app_call( )` to change that (`0` reads all).
- **Standard ABAP only.** DDIC search helps are not released in ABAP Cloud.

Install the toolkit like any other [add-on](/resources/addons). The [generic search help builder](https://github.com/axelmohnen/a2UI5-generic_search_hlp) is a community project for the same task.

## Custom Dialog

For a filter bar with several columns, ranges or a fuzzy search, build the value help as a separate app with its own view and call it with `nav_app_call( )`. See [Popup → Separated App](/cookbook/popup_popover/popup#separated-app).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Value Help: Suggestions and F4 Dialog | [`Z2UI5_CL_SMP_APP_009`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_009.clas.abap) |
| MultiInput with Tokens (C) | [`Z2UI5_CL_SMP_APP_078`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_078.clas.abap) |

<!-- samples:end -->
