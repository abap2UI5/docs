---
outline: [2, 4]
description: Unit-test the app class like any ABAP class — the data methods are plain ABAP, the test class never touches the UI, and the structure from Step 10 is what makes that possible.
---
# Step 12: Unit Tests

The app has been in production since [Step 11](/tutorials/step-11), and changes
will keep coming — a new filter, a second editable field, the next framework
release. This step adds unit tests to the walkthrough app. abap2UI5 needs
nothing special for this: the methods worth testing are plain ABAP, so the test
class looks like any other ABAP Unit test class.

## The Class Under Test

The tests run against the class of [Step 10](/tutorials/step-10) with its demo
data. It is folded here in full so this step stands on its own:

::: details The complete class — `zcl_app_walkthrough`, as Step 10 left it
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
    DATA s_edit     TYPE ty_s_invoice.

  PROTECTED SECTION.
    DATA client TYPE REF TO z2ui5_if_client.

    METHODS on_event.
    METHODS view_display.
    METHODS popup_edit_display.
    METHODS data_read.
    METHODS data_update.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_app_walkthrough IMPLEMENTATION.

  METHOD z2ui5_if_app~main.

    me->client = client.
    IF client->check_on_navigated( ).
      view_display( ).
    ELSEIF client->check_on_event( ).
      on_event( ).
    ENDIF.

  ENDMETHOD.


  METHOD on_event.

    " get_event( ) holds the name passed to _event( );
    " get_event_arg( ) returns the extra argument attached via arg
    CASE client->get_event( ).
      WHEN `READ`.
        data_read( ).
      WHEN `EDIT`.
        s_edit = VALUE #( t_invoices[ product = client->get_event_arg( ) ] OPTIONAL ).
        popup_edit_display( ).
      WHEN `SAVE`.
        data_update( ).
        client->popup_destroy( ).
        client->message_toast_display( |{ s_edit-product } updated.| ).
    ENDCASE.

  ENDMETHOD.


  METHOD view_display.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`      v = `sap.m`
            )->a( n = `xmlns:mvc`  v = `sap.ui.core.mvc`
            )->a( n = `xmlns:form` v = `sap.ui.layout.form` ).

    DATA(page) = view->ele( `Shell`
        )->ele( `Page`
            )->a( n = `title`          v = `Walkthrough - Step 10`
            )->a( n = `navButtonPress` v = client->_event_nav_app_leave( )
            )->a( n = `showNavButton`  b = client->check_app_prev_stack( ) ).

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

    DATA(tab) = page->ele( `Table`
        )->a( n = `headerText` v = `Invoices`
        )->a( n = `items`      v = client->_bind( t_invoices ) ).

    tab->ele( `columns`

        )->ele( `Column`
            )->tag( `Text`
                )->a( n = `text` v = `Product`

        )->end(
        )->ele( `Column`
            )->tag( `Text`
                )->a( n = `text` v = `Supplier`

        )->end(
        )->ele( `Column`
            )->tag( `Text`
                )->a( n = `text` v = `Quantity`

        )->end(
        )->ele( `Column`
            )->tag( `Text`
                )->a( n = `text` v = `Delivery Date`

        )->end(
        )->ele( `Column`
            )->a( n = `width` v = `10%` ).

    tab->ele( `items`
        )->ele( `ColumnListItem`
            )->ele( `cells`

                )->tag( `Text`
                    )->a( n = `text` v = `{PRODUCT}`
                )->tag( `Text`
                    )->a( n = `text` v = `{SUPPLIER}`
                )->tag( `Text`
                    )->a( n = `text` v = `{QUANTITY}`
                )->tag( `Text`
                    )->a( n = `text` v = `{DELIVERY_DATE}`
                )->tag( `Button`
                    )->a( n = `icon`    v = `sap-icon://edit`
                    )->a( n = `tooltip` v = `Edit delivery date`
                    )->a( n = `press`   v = client->_event( val = `EDIT` arg = `${PRODUCT}` ) ).

    client->view_display( view->stringify( ) ).

  ENDMETHOD.


  METHOD popup_edit_display.

    DATA(popup) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `FragmentDefinition` ns = `core`
            )->a( n = `xmlns`      v = `sap.m`
            )->a( n = `xmlns:core` v = `sap.ui.core`

            )->ele( `Dialog`
                )->a( n = `title` t = |Edit { s_edit-product }|

                )->ele( `content`

                    )->tag( `Label`
                        )->a( n = `text` v = `Delivery Date`
                    )->tag( `DatePicker`
                        )->a( n = `value`       v = client->_bind( s_edit-delivery_date )
                        )->a( n = `valueFormat` v = `yyyy-MM-dd`

                )->end(

                )->ele( `buttons`

                    )->tag( `Button`
                        )->a( n = `text`  v = `Cancel`
                        )->a( n = `press` v = client->follow_up_action( val = client->cs_event-popup_close )
                    )->tag( `Button`
                        )->a( n = `text`  v = `Save`
                        )->a( n = `press` v = client->_event( `SAVE` )
                        )->a( n = `type`  v = `Emphasized` ).

    client->popup_display( popup->stringify( ) ).

  ENDMETHOD.


  METHOD data_read.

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

  ENDMETHOD.


  METHOD data_update.

    " in your system, persist the change first, e.g.:
    " UPDATE zinvoice SET delivery_date = @s_edit-delivery_date
    "   WHERE product = @s_edit-product.
    " COMMIT WORK.
    " and keep the line below: it updates the table on the screen
    t_invoices[ product = s_edit-product ]-delivery_date = s_edit-delivery_date.

  ENDMETHOD.

ENDCLASS.
```
:::

## The Test Class

Tests live in the class's **Test Classes** include (the *Test Classes* tab in
ADT). Nothing abap2UI5-specific is in them:

```abap
CLASS ltcl_walkthrough DEFINITION DEFERRED.
CLASS zcl_app_walkthrough DEFINITION LOCAL FRIENDS ltcl_walkthrough.

CLASS ltcl_walkthrough DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS read_filters_by_supplier FOR TESTING.
    METHODS read_filters_by_date     FOR TESTING.
    METHODS update_writes_back       FOR TESTING.

ENDCLASS.

CLASS ltcl_walkthrough IMPLEMENTATION.

  METHOD read_filters_by_supplier.

    DATA(cut) = NEW zcl_app_walkthrough( ).
    cut->s_search-supplier = `Green Growers`.

    cut->data_read( ).

    cl_abap_unit_assert=>assert_equals(
        act = lines( cut->t_invoices )
        exp = 2
        msg = `expected exactly the two Green Growers invoices` ).

  ENDMETHOD.


  METHOD read_filters_by_date.

    DATA(cut) = NEW zcl_app_walkthrough( ).
    cut->s_search-date_from = `2026-08-01`.

    cut->data_read( ).

    cl_abap_unit_assert=>assert_not_initial( cut->t_invoices ).
    LOOP AT cut->t_invoices INTO DATA(ls_invoice).
      cl_abap_unit_assert=>assert_true(
          act = xsdbool( ls_invoice-delivery_date >= `2026-08-01` )
          msg = |{ ls_invoice-product } lies before the date filter| ).
    ENDLOOP.

  ENDMETHOD.


  METHOD update_writes_back.

    DATA(cut) = NEW zcl_app_walkthrough( ).
    cut->data_read( ).

    cut->s_edit = VALUE #( product = `Milk` delivery_date = `2026-09-01` ).
    cut->data_update( ).

    cl_abap_unit_assert=>assert_equals(
        act = cut->t_invoices[ product = `Milk` ]-delivery_date
        exp = `2026-09-01` ).

  ENDMETHOD.

ENDCLASS.
```

Run them in ADT with `Ctrl+Shift+F10`. Three tests, three entry points:

- **`read_filters_by_supplier`** fills the selection screen's backing
  structure `s_search` — a plain public attribute — calls `data_read` and
  counts the result. No button was pressed and no view was built: the test
  enters through the same attribute the UI binds.
- **`read_filters_by_date`** does the same for the date filter and checks a
  property of every row rather than a count. The `assert_not_initial( )` before
  the loop matters: over an empty table the loop would check nothing and the
  test would pass.
- **`update_writes_back`** plays the popup workflow without the popup: fill
  `s_edit` the way the dialog's bindings would, call `data_update`, and check
  the table.

With the `SELECT` and the `UPDATE` of
[Step 11](/tutorials/step-11#make-the-data-real) in place, all three tests need
a test double for the database table: all three call `data_read`, and the last
one would change and commit real data. If you typed the dates as `d` there,
write them as `20260801` in these tests. The same holds for the
[roundtrip test](#testing-the-roundtrip) below.

## Why This Worked

- **The tests never mock the framework.** `main` is a dispatcher and the
  handler methods do not take `client` as a parameter — so the logic under
  test is reachable without a framework object. That is the result of Step
  10's structure.
- **`LOCAL FRIENDS` opens the protected section.** `data_read` and
  `data_update` are protected — implementation, not model. The two lines
  above the test class (`DEFERRED`, then `LOCAL FRIENDS`) let the test class
  call them anyway, without making them public for everyone. Do not skip
  them: without `LOCAL FRIENDS` the class fails to activate on a real system
  even where a linter stays quiet.
- **Public attributes are the natural test interface.** The same attributes
  the framework serializes and the view binds — `s_search`, `t_invoices`,
  `s_edit` — are what tests fill and assert on. The UI enters the class the
  same way the test does.

The unit tests do not cover the view: whether `Table` has an `items`
aggregation is not a question ABAP can answer. The
[abap2UI5 linter](/advanced/linter) answers it without a system: it
reconstructs the view from the builder chain and validates it against UI5. The
[tooling page](/advanced/tooling) shows how it runs in CI.

## Testing the Roundtrip

The tests above stop at the class: they call the data methods and never go
through `main( )`. A test can also cover the whole user session: the
typed value, the event, the framework's dispatch, the draft, the popup.
[abap2UI5/headless-frontend](https://github.com/abap2UI5/headless-frontend)
brings the tool for that, `z2ui5_cl_frontend_sim`. It plays the browser's side
of the protocol inside ABAP and drives the app through the real framework, one
roundtrip per call, without a browser, HTTP or a test double of the client.
Install it with abapGit next to abap2UI5 (1.152.0 or later), like the
framework itself. The test goes into the same *Test Classes* include, in a
class of its own:

```abap
CLASS ltcl_walkthrough_roundtrip DEFINITION FINAL
  FOR TESTING RISK LEVEL DANGEROUS DURATION SHORT.

  PRIVATE SECTION.
    METHODS edit_delivery_date FOR TESTING.

ENDCLASS.

CLASS ltcl_walkthrough_roundtrip IMPLEMENTATION.

  METHOD edit_delivery_date.

    DATA(sim) = z2ui5_cl_frontend_sim=>start_instance( NEW zcl_app_walkthrough( ) ).

    sim->set_value( name = `S_SEARCH/SUPPLIER` value = `Green Growers` ).
    sim->click( `READ` ).
    cl_abap_unit_assert=>assert_equals(
        act = sim->get_value( `T_INVOICES/1/PRODUCT` )
        exp = `Milk` ).

    sim->click( event = `EDIT` t_arg = VALUE #( ( `Milk` ) ) ).
    sim->set_value( name = `S_EDIT/DELIVERY_DATE` value = `2026-09-01` ).
    sim->click( `SAVE` ).

    DATA(messages) = sim->get_messages( only_last = abap_true ).
    cl_abap_unit_assert=>assert_equals(
        act = messages[ 1 ]-text
        exp = `Milk updated.` ).
    cl_abap_unit_assert=>assert_initial( sim->get_popup( ) ).
    cl_abap_unit_assert=>assert_equals(
        act = sim->get_value( `T_INVOICES/1/DELIVERY_DATE` )
        exp = `2026-09-01` ).

  ENDMETHOD.

ENDCLASS.
```

`start_instance( )` is the first roundtrip, run on the instance the test
created. `set_value( )` is what the user types into a bound control, named by
its model path, and `click( )` is a press of a control wired with `_event( )` -
`t_arg` carries what the `arg` of `EDIT` would send, here the product of the
row. The value typed after `EDIT` goes into the popup, because the popup is
the layer on top, and `SAVE` is fired from there.

The test holds no instance after the start: every roundtrip saves the app as a
draft and the next one restores it from there, as in the browser. So it
asserts on what the browser would show. `get_value( )` reads the model the
screen holds, table rows counted from 1, and `get_messages( )` the toasts and
message boxes; `get_view( )` and `get_popup( )` answer the XML of the open
views, and `cl_abap_unit_assert=>assert_initial( sim->check_view( ) )` after a
step checks them against the rules UI5 would refuse.

Unlike the unit tests above, these roundtrips write their drafts into the draft
table, as a browser session does - which is why the class is its own and says
`RISK LEVEL DANGEROUS`. The drafts expire like every other
([Draft Table Growth](/configuration/sizing#draft-table-growth)).

## What to Take Away

- An abap2UI5 app is testable like any ABAP class, because it *is* one —
  no UI5 runtime, no HTTP, no mock of the framework
- Test through the same public attributes the view binds; call the data
  methods directly
- `DEFERRED` + `LOCAL FRIENDS` is the pattern for testing protected methods —
  and a missing `LOCAL FRIENDS` is an activation error, not a style issue
- Logic is checked by unit tests, a whole session by the roundtrip test, and
  the view by the linter, without an SAP system

That is the end of the walkthrough. The [Cookbook](/cookbook/) covers
every topic again as a reference chapter, and the
[sample catalog](https://abap2ui5.github.io/samples-site/) continues from here.
