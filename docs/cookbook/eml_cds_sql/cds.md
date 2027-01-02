---
outline: [2, 4]
description: Read a CDS view - a VDM view such as I_SalesOrder or your own - with ABAP SQL in an abap2UI5 app and show the rows in a UI5 table.
---
# CDS

An abap2UI5 app reads a CDS view with ABAP SQL, as it reads a database table, and binds the result to the UI5 view. Use a CDS view when one covers your data: a released VDM view such as `I_SalesOrder`, or your own.

## ABAP CDS
The example reads sales orders from `I_SalesOrder`, a view of the Virtual Data Model (VDM), and shows them in a UI5 table:
<!-- playground: no Run button — reads the CDS view I_SalesOrder, which only a system has -->
```abap
CLASS zcl_sample_cds DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mt_salesorder TYPE STANDARD TABLE OF I_SalesOrder WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_cds IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      SELECT FROM I_SalesOrder
       FIELDS salesorder, salesordertype, salesorganization
       INTO CORRESPONDING FIELDS OF TABLE @mt_salesorder
       UP TO 10 ROWS.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->ele( `Table`
                      )->a( n = `items` v = client->_bind( mt_salesorder )

                      )->ele( `columns`
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `SalesOrder`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `SalesOrderType`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `SalesOrganization`
                          )->end(

                      )->end(

                      )->ele( `items`
                          )->ele( `ColumnListItem`
                              )->ele( `cells`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{SALESORDER}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{SALESORDERTYPE}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{SALESORGANIZATION}` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

- `INTO CORRESPONDING FIELDS OF` is needed because the table has every field of the view and the `SELECT` reads three. Without it, the columns are filled from left to right.
- In the UI5 view, write the field names in upper case (`{SALESORDER}`), whatever their spelling in CDS.
