---
outline: [2, 4]
description: A selection form above the list, and reading the data it asks for — the shape of a classic ABAP report.
samples:
  - z2ui5_cl_smp_app_011
---
# Step 8: Selection Screen

Real apps ask before they read: a selection form on top, a button, the result
below. Against Step 7:

- the new structure `s_search` holds the selection, and a form above the list
  fills it,
- the list starts empty: the new event `READ` fills it, not the start of the
  app,
- an invoice has a `delivery_date`, which the list shows in place of the
  quantity,
- the row click and the dialog are left out to keep the step short; they return
  in [Step 9](/tutorials/step-9).

```abap
CLASS zcl_app_walkthrough DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    TYPES:
      BEGIN OF ty_s_invoice,
        product       TYPE string,
        supplier      TYPE string,
        quantity      TYPE string,
        delivery_date TYPE string,
      END OF ty_s_invoice.

    DATA:
      BEGIN OF s_search,
        supplier  TYPE string,
        date_from TYPE string,
        date_to   TYPE string,
      END OF s_search.

    DATA t_invoices TYPE STANDARD TABLE OF ty_s_invoice WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_app_walkthrough IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:mvc`  v = `sap.ui.core.mvc`
              )->a( n = `xmlns:form` v = `sap.ui.layout.form` ).

      DATA(page) = view->ele( `Shell`
          )->ele( `Page`
              )->a( n = `title` v = `Walkthrough - Step 8` ).

      page->ele( n = `SimpleForm` ns = `form`
          )->a( n = `title`    v = `Selection`
          )->a( n = `editable` v = `true`

          )->ele( n = `content` ns = `form`

              )->tag( `Label`
                  )->a( n = `text` v = `Supplier`
              )->tag( `Input`
                  )->a( n = `value` v = client->_bind( s_search-supplier )
              )->tag( `Label`
                  )->a( n = `text` v = `Delivery Date From`
              )->tag( `DatePicker`
                  )->a( n = `value`       v = client->_bind( s_search-date_from )
                  )->a( n = `valueFormat` v = `yyyy-MM-dd`
              )->tag( `Label`
                  )->a( n = `text` v = `Delivery Date To`
              )->tag( `DatePicker`
                  )->a( n = `value`       v = client->_bind( s_search-date_to )
                  )->a( n = `valueFormat` v = `yyyy-MM-dd`
              )->tag( `Button`
                  )->a( n = `text`  v = `Read Invoices`
                  )->a( n = `press` v = client->_event( `READ` )
                  )->a( n = `type`  v = `Emphasized` ).

      page->ele( `List`
          )->a( n = `headerText` v = `Invoices`
          )->a( n = `items`      v = client->_bind( t_invoices )

          )->ele( `items`
              )->tag( `StandardListItem`
                  )->a( n = `title`       v = `{PRODUCT}`
                  )->a( n = `description` v = `{SUPPLIER}`
                  )->a( n = `info`        v = `{DELIVERY_DATE}` ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `READ` ).

      " demo data — in your system, replace this with a SELECT, e.g.:
      " SELECT product, supplier, quantity, delivery_date
      "   FROM zinvoice
      "   WHERE supplier      LIKE @( |%{ s_search-supplier }%| )
      "     AND delivery_date >= @s_search-date_from
      "     AND delivery_date <= @( COND string( WHEN s_search-date_to IS INITIAL
      "                                          THEN `9999-12-31`
      "                                          ELSE s_search-date_to ) )
      "   INTO TABLE @t_invoices.
      " (an empty field filters nothing, as with the DELETEs below)
      t_invoices = VALUE #(
          ( product = `Pineapple`    supplier = `ACME`          quantity = `21` delivery_date = `2026-07-15` )
          ( product = `Milk`         supplier = `Green Growers` quantity = `4`  delivery_date = `2026-07-20` )
          ( product = `Canned Beans` supplier = `Corner Deli`   quantity = `3`  delivery_date = `2026-08-01` )
          ( product = `Salad`        supplier = `Green Growers` quantity = `2`  delivery_date = `2026-08-10` )
          ( product = `Bread`        supplier = `Corner Deli`   quantity = `1`  delivery_date = `2026-08-12` ) ).

      IF s_search-supplier IS NOT INITIAL.
        " NS = `contains no string` — drop the rows whose supplier does not match
        DELETE t_invoices WHERE supplier NS s_search-supplier.
      ENDIF.

      IF s_search-date_from IS NOT INITIAL.
        DELETE t_invoices WHERE delivery_date < s_search-date_from.
      ENDIF.

      IF s_search-date_to IS NOT INITIAL.
        DELETE t_invoices WHERE delivery_date > s_search-date_to.
      ENDIF.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

::: tip You should see
A form titled **Selection** with the fields **Supplier**, **Delivery Date
From** and **Delivery Date To**, and a button **Read Invoices**. The list under
it is empty. Press the button: the list fills, with the delivery date on the
right. Enter `green` as the supplier and press it again: only the two invoices
of **Green Growers** stay.
:::

## What Is New

Only **one idea is new**: the app reads the data on an event, not at the start.
The other points are details of the form.

### The New Idea

- **The event handler reads data, and nothing else.** The `READ` branch needs no
  `view_display( )`: only `t_invoices` changed, and the framework sends changed
  bound data with the response.
- **The demo data stands for a `SELECT`.** In your system, the `VALUE #( … )`
  and the three `DELETE`s are one `SELECT` with a `WHERE` clause
  ([Step 11](/tutorials/step-11#make-the-data-real) makes the change).

### Details of the Form

- **The chain is split.** `page` holds the `Page`; the form and the list are
  each added to it in a statement of their own. See
  [Building a View](/cookbook/view/definition).
- **`SimpleForm` needs its own namespace.** `xmlns:form` is declared on the
  root, and `SimpleForm` and its `content` aggregation are written with
  `` ns = `form` ``. The form lays out the label/field pairs by itself.
- **`DatePicker` with `valueFormat`.** The picker shows the date in the user's
  locale and hands your attribute the format you asked for. In `yyyy-MM-dd`,
  two strings compare like the dates they hold. The same pattern works for an
  attribute of type `d`: see [Formatter → Date](/cookbook/model/formatter#date).

Next, the list becomes a table.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Editable Cells, Add and Delete Rows | [`Z2UI5_CL_SMP_APP_011`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_011.clas.abap) |

<!-- samples:end -->
