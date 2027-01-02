---
outline: [2, 4]
description: Read and change database data with ABAP SQL in an abap2UI5 app and bind the result straight to a UI5 table - SELECT, INSERT, UPDATE, DELETE as in any ABAP program.
---
# ABAP SQL

An abap2UI5 app class issues `SELECT`, `INSERT`, `UPDATE`, `DELETE`, and `MODIFY` as any ABAP program does, and binds the result straight to a UI5 view.

## Read Data

The example selects flights from the `sflight` table and shows them in a UI5 table:
<!-- playground: no Run button — SELECTs from SFLIGHT, which no browser database has -->
```abap
CLASS zcl_sample_sql DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mt_flights TYPE STANDARD TABLE OF sflight WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_sql IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      SELECT FROM sflight
        FIELDS carrid, connid, fldate, price, currency
        ORDER BY carrid, connid, fldate
        INTO CORRESPONDING FIELDS OF TABLE @mt_flights
        UP TO 50 ROWS.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->ele( `Table`
                          )->a( n = `items` v = client->_bind( mt_flights )

                          )->ele( `columns`
                              )->ele( `Column`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `Carrier`
                              )->end(
                              )->ele( `Column`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `Connection`
                              )->end(
                              )->ele( `Column`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `Date`
                              )->end(
                              )->ele( `Column`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `Price`
                              )->end(

                          )->end(

                          )->ele( `items`
                              )->ele( `ColumnListItem`
                                  )->ele( `cells`
                                      )->tag( `Text`
                                          )->a( n = `text` v = `{CARRID}`
                                      )->tag( `Text`
                                          )->a( n = `text` v = `{CONNID}`
                                      )->tag( `Text`
                                          )->a( n = `text` v = `{FLDATE}`
                                      )->tag( `Text`
                                          )->a( n = `text` v = `{PRICE} {CURRENCY}` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Filter with a Search Field

Bind the search term with `_bind( )` and re-run the `SELECT` on every `SEARCH` event. The view needs a `SearchField`:
```abap
)->tag( `SearchField`
    )->a( n = `value`  v = client->_bind( mv_search )
    )->a( n = `search` v = client->_event( `SEARCH` )
```

`mv_search` and `mt_carriers` are attributes in the `PUBLIC SECTION`; `render( )` sends the view once, and the new rows follow on their own:
```abap
IF client->check_on_navigated( ).

  load_data( ).
  render( ).

ELSEIF client->check_on_event( `SEARCH` ).

  load_data( ).
ENDIF.
```

```abap
METHOD load_data.

  SELECT FROM scarr
    FIELDS carrid, carrname, url
    WHERE carrname LIKE @( |%{ mv_search }%| )
    INTO CORRESPONDING FIELDS OF TABLE @mt_carriers
    UP TO 100 ROWS.

ENDMETHOD.
```

An empty search term becomes `%%` and finds every row. For a search that forgives typos, see [Fuzzy Search](/cookbook/eml_cds_sql/fuzzy_search).

## Aggregations and Joins

Aggregations and joins work as in any ABAP report. To bind the result, read it into a table in the `PUBLIC SECTION` with the components `carrid`, `carrname` and `total_seats`; a local `@DATA(…)` table cannot be bound:
```abap
SELECT FROM sflight AS f
  INNER JOIN scarr AS c ON c~carrid = f~carrid
  FIELDS f~carrid, c~carrname, SUM( f~seatsocc ) AS total_seats
  GROUP BY f~carrid, c~carrname
  ORDER BY total_seats DESCENDING
  INTO CORRESPONDING FIELDS OF TABLE @mt_stats
  UP TO 20 ROWS.
```

## Change Data

Issue `INSERT`, `UPDATE`, `DELETE`, and `MODIFY` from event handlers and end the transaction explicitly, with `COMMIT WORK` or `ROLLBACK WORK`. Do not leave it open: abap2UI5 runs a `ROLLBACK WORK` after `main( )`, except in a [stateful](/cookbook/expert_more/statefulness) app, so a change without a commit is lost.
```abap
ELSEIF client->check_on_event( `SAVE` ).

  MODIFY zorders FROM TABLE @mt_orders.
  IF sy-subrc = 0.
    COMMIT WORK.
    client->message_toast_display( `Saved` ).
  ELSE.
    ROLLBACK WORK.
    client->message_box_display( text = `Not saved`
                                 type = `error` ).
  ENDIF.
```

::: tip
For data of the Virtual Data Model, read from a [CDS view](/cookbook/eml_cds_sql/cds) instead of base tables — it brings business semantics, associations, and authorization checks.
:::
