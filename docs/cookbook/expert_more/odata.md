---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_315
  - z2ui5_cl_smps_app_314
description: Bind a view to an OData V2 service next to the ABAP model with the set_odata_model frontend action - a named model, several models, the annotation URI, and column labels read from the service metadata.
---
# OData

By default, a view binds public attributes of the app class with `_bind`. For large datasets, a view can also bind an existing OData service: OData brings pagination and growing.

## Define Additional Model
The action creates the model and exposes it under the name `FLIGHT`:
```abap
client->follow_up_action(
    val   = z2ui5_if_client=>cs_event-set_odata_model
    t_arg = VALUE #(
        ( `/sap/opu/odata/DMO/UI_FLIGHT_R_V2/` )
        ( `FLIGHT` ) ) ).
```

`t_arg` is positional:

1. the service URL
2. the model name (empty for the view's default model)
3. optional: the URI of an annotation file the model loads with its metadata. Smart controls read their `UI.LineItem` and value-help annotations from it.

The browser fetches the service itself; the ABAP side of the app never reads it. So the service must be on the same origin as the abap2UI5 page and active, and the logged-in user needs the authorization for it. The services on this page belong to SAP's flight reference scenario (`/DMO/`, ABAP Platform 1909 or higher): install it and publish its OData V2 service bindings `/DMO/UI_FLIGHT_R_V2` and `/DMO/API_TRAVEL_U_V2` in ADT, or use V2 services of your own.

The model belongs to the main view: it is created when the action runs and destroyed with the next `view_display( )`. So the action goes next to the display, in the navigated branch, not into every handler.

With an empty model name the service replaces the default model, and the app's own data moves to a model named `http`: bind it with `_bind( val = … switch_default_model = abap_true )`, see [Binding](/cookbook/model/binding#switch-default-model).

## Bind Data
Bind the OData model in the view. For a non-default model, name the model in every binding:
```abap
DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
    )->ele( n = `View` ns = `mvc`
        )->a( n = `xmlns`     v = `sap.m`
        )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

        )->ele( `Page`
            )->ele( `Table`
                )->a( n = `items`   v = `{FLIGHT>/Airport}`
                )->a( n = `growing` b = abap_true

                )->ele( `columns`
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `AirportID`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `Name`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `City`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `CountryCode`
                    )->end(

                )->end(

                )->ele( `items`
                    )->ele( `ColumnListItem`
                        )->ele( `cells`
                            )->tag( `Text`
                                )->a( n = `text` v = `{FLIGHT>AirportID}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{FLIGHT>Name}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{FLIGHT>City}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{FLIGHT>CountryCode}` ).
```
`growing` loads the data in batches instead of all at once.

## Full Example
The view and the model are set up once, in the navigated branch; an event handler would leave both alone:
```abap
CLASS zcl_sample_odata DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_odata IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->ele( `Table`
                      )->a( n = `items`   v = `{FLIGHT>/Airport}`
                      )->a( n = `growing` b = abap_true

                      )->ele( `columns`
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `AirportID`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `Name`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `City`
                          )->end(
                          )->ele( `Column`
                              )->tag( `Text`
                                  )->a( n = `text` v = `CountryCode`
                          )->end(

                      )->end(

                      )->ele( `items`
                          )->ele( `ColumnListItem`
                              )->ele( `cells`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{FLIGHT>AirportID}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{FLIGHT>Name}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{FLIGHT>City}`
                                  )->tag( `Text`
                                      )->a( n = `text` v = `{FLIGHT>CountryCode}` ).

      client->view_display( view->stringify( ) ).

      client->follow_up_action(
          val   = z2ui5_if_client=>cs_event-set_odata_model
          t_arg = VALUE #(
              ( `/sap/opu/odata/DMO/UI_FLIGHT_R_V2/` )
              ( `FLIGHT` ) ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Multiple OData Models
A view can bind several OData models: call the action once per model, each with its own name. A model under the name `TRAVEL`:
```abap
DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
    )->ele( n = `View` ns = `mvc`
        )->a( n = `xmlns`     v = `sap.m`
        )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

        )->ele( `Page`
            )->ele( `Table`
                )->a( n = `items`   v = `{TRAVEL>/BookingSupplement}`
                )->a( n = `growing` b = abap_true

                )->ele( `columns`
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `TravelID`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `BookingID`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `BookingSupplementID`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `SupplementID`
                    )->end(

                )->end(

                )->ele( `items`
                    )->ele( `ColumnListItem`
                        )->ele( `cells`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>TravelID}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>BookingID}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>BookingSupplementID}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>SupplementID}` ).

client->view_display( view->stringify( ) ).

client->follow_up_action(
    val   = z2ui5_if_client=>cs_event-set_odata_model
    t_arg = VALUE #(
        ( `/sap/opu/odata/DMO/API_TRAVEL_U_V2/` )
        ( `TRAVEL` ) ) ).
```

## Metadata Binding
SAP OData services often carry extra annotations in their metadata, here `/sap/opu/odata/DMO/API_TRAVEL_U_V2/$metadata`. The definition of the entity `Currency`, shortened:
```xml
<EntityType Name="Currency" sap:label="Währung">
  <Property Name="Currency" Type="Edm.String"
            sap:label="Währung"/>
  <Property Name="Currency_Text" Type="Edm.String"
            sap:label="Beschreibung"/>
  <Property Name="Decimals" Type="Edm.Byte"
            sap:label="Dezimalstellen"/>
  <Property Name="CurrencyISOCode" Type="Edm.String"
            sap:label="ISO-Code"/>
</EntityType>
```
Bind these annotations in the view to reuse backend translations, for example as a `label`. The metadata binding path follows this pattern:

```text
{MODEL>/#EntityType/PropertyName/@sap:annotation}
```

- **`TRAVEL>`** — the named OData model
- **`/#Currency`** — `#` switches to the metadata document, `Currency` is the entity type name (it must exactly match `<EntityType Name="Currency">`)
- **`/Currency`** — the property name within that entity type
- **`/@sap:label`** — the SAP annotation attribute (here: the translated label text)

So `{TRAVEL>/#Currency/Currency/@sap:label}` resolves to the value of `sap:label="Währung"` from the metadata — shown in the user's logon language.

```abap
DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
    )->ele( n = `View` ns = `mvc`
        )->a( n = `xmlns`     v = `sap.m`
        )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

        )->ele( `Page`
            )->ele( `Table`
                )->a( n = `items`   v = `{TRAVEL>/Currency}`
                )->a( n = `growing` b = abap_true

                )->ele( `columns`
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `{TRAVEL>/#Currency/Currency/@sap:label}`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `{TRAVEL>/#Currency/Currency_Text/@sap:label}`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `{TRAVEL>/#Currency/Decimals/@sap:label}`
                    )->end(
                    )->ele( `Column`
                        )->tag( `Text`
                            )->a( n = `text` v = `{TRAVEL>/#Currency/CurrencyISOCode/@sap:label}`
                    )->end(
                )->end(

                )->ele( `items`
                    )->ele( `ColumnListItem`
                        )->ele( `cells`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>Currency}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>Currency_Text}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>Decimals}`
                            )->tag( `Text`
                                )->a( n = `text` v = `{TRAVEL>CurrencyISOCode}` ).

client->view_display( view->stringify( ) ).

client->follow_up_action(
    val   = z2ui5_if_client=>cs_event-set_odata_model
    t_arg = VALUE #(
        ( `/sap/opu/odata/DMO/API_TRAVEL_U_V2/` )
        ( `TRAVEL` ) ) ).
```

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Two Models in One View — one table bound to each, column headers from the metadata | [`Z2UI5_CL_SMPS_APP_315`](https://github.com/abap2UI5/samples-stack/blob/main/src/01/z2ui5_cl_smps_app_315.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `01-odata` |
| Switch Default Model — device, HTTP and OData model side by side - GWSAMPLE_BASIC | [`Z2UI5_CL_SMPS_APP_314`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_314.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |

<!-- samples:end -->
