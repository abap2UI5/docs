---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_120
description: Read the device position into bound attributes with the invisible Geolocation control - its properties, the finished and error events, and what a denied permission does.
---
# Geolocation

The invisible custom control `z2ui5:Geolocation` reads the device position into bound attributes and then fires `finished`.

It reads once per `view_display( )`. To read the position again, display the view again on a user event such as a button press - not in the `finished` handler, or each `finished` starts the next read.

```abap
CLASS zcl_sample_geolocation DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA longitude TYPE string.
    DATA latitude TYPE string.
    DATA altitude TYPE string.
    DATA speed TYPE string.
    DATA altitudeaccuracy TYPE string.
    DATA accuracy TYPE string.
    DATA heading TYPE string.
    DATA error TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_geolocation IMPLEMENTATION.

  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).
      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`       v = `sap.m`
              )->a( n = `xmlns:mvc`   v = `sap.ui.core.mvc`
              )->a( n = `xmlns:z2ui5` v = `z2ui5.cc`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->a( n = `title` v = `Geolocation`

                      )->tag( n = `Geolocation` ns = `z2ui5`
                          )->a( n = `finished`         v = client->_event( `POST` )
                          )->a( n = `error`            v = client->_event( val   = `GEO_ERROR`
                                                                           t_arg = VALUE #( ( `${$parameters>/code}` )
                                                                                            ( `${$parameters>/message}` ) ) )
                          )->a( n = `longitude`        v = client->_bind( longitude )
                          )->a( n = `latitude`         v = client->_bind( latitude )
                          )->a( n = `altitude`         v = client->_bind( altitude )
                          )->a( n = `altitudeAccuracy` v = client->_bind( altitudeaccuracy )
                          )->a( n = `accuracy`         v = client->_bind( accuracy )
                          )->a( n = `speed`            v = client->_bind( speed )
                          )->a( n = `heading`          v = client->_bind( heading )

                      " the control itself draws nothing: show the attributes
                      )->ele( `List`
                          )->a( n = `headerText` v = `Device position`
                          )->ele( `items`
                              )->tag( `DisplayListItem`
                                  )->a( n = `label` v = `Latitude`
                                  )->a( n = `value` v = client->_bind( latitude )
                              )->tag( `DisplayListItem`
                                  )->a( n = `label` v = `Longitude`
                                  )->a( n = `value` v = client->_bind( longitude )
                              )->tag( `DisplayListItem`
                                  )->a( n = `label` v = `Altitude`
                                  )->a( n = `value` v = client->_bind( altitude )
                              )->tag( `DisplayListItem`
                                  )->a( n = `label` v = `Accuracy`
                                  )->a( n = `value` v = client->_bind( accuracy )
                              )->tag( `DisplayListItem`
                                  )->a( n = `label` v = `Error`
                                  )->a( n = `value` v = client->_bind( error ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `POST` ).
      "process geolocation data here...

    ELSEIF client->check_on_event( `GEO_ERROR` ).
      error = |{ client->get_event_arg( 1 ) }: { client->get_event_arg( 2 ) }|.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

## Properties and Events

| Property | |
|---|---|
| `longitude`, `latitude`, `altitude`, `accuracy`, `altitudeAccuracy`, `speed`, `heading` | the position, as strings; a value the device cannot give — the altitude on a desktop, the heading of a device at rest — is empty |
| `enableHighAccuracy` | `true` asks the device for its best source (GPS rather than the network); default `false` |
| `timeout` | milliseconds until the read fails with code `3`; default `5000`, also for an empty, `0` or negative value |

| Event | |
|---|---|
| `finished` | the position was read and the bound properties hold it |
| `error` | the position could not be read; the parameters are `code` and `message`. Codes: `1` permission denied, `2` position unavailable, `3` timeout, `0` no Geolocation API in the browser |

Handle `error`: otherwise a denied permission shows only in the browser console. `finished` does not fire, and the bound attributes stay empty.

::: tip **Browser Permissions**
The user must grant permission in the browser. Serve the app over HTTPS: most browsers block geolocation on non-secure origins.
:::

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Geolocation from the Browser (C) | [`Z2UI5_CL_SMP_APP_120`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_120.clas.abap) |

<!-- samples:end -->
