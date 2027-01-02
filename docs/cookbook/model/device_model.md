---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_445
description: The device model in abap2UI5 - device, browser, OS and viewport information bound in the view through the UI5 device model, or read in ABAP from client->get( )-s_device.
---
# Device Model

Device information is available in two places: in the view via the UI5 device model (frontend), and in ABAP logic via `client->get( )-s_device` (backend).

## Frontend

The device model is bound to the view under the name `device`. Standard UI5 binding syntax shows device properties without a backend roundtrip:
```abap
    )->tag( `Input`
        )->a( n = `description` v = `device model - resize - width`
        )->a( n = `value`       v = `{device>/resize/width}` )
```
For all parameters, see the [UI5 docs](https://sapui5.hana.ondemand.com/sdk/#/api/sap.ui.Device).

## Backend
In ABAP logic (e.g., to adapt behavior to the browser or screen size), read the device information from `client->get( )-s_device`. It needs no custom control and no extra event: the structure is filled on every roundtrip. The browser sends the device profile once per page load, and orientation and size again when they change:

```abap
DATA(device) = client->get( )-s_device.

DATA(system)      = device-system.            " e.g. `desktop`, `phone`, `tablet`
DATA(orientation) = device-orientation.       " `landscape` | `portrait`

DATA(browser)     = device-browser-name.      " UI5's short code: `cr`, `ff`, `sf`, `ed`
DATA(brw_version) = device-browser-version.

DATA(os)          = device-os-name.           " `win`, `mac`, `linux`, `ios`, `android`
DATA(os_version)  = device-os-version.

DATA(width)       = device-resize-width.      " current viewport, in px
DATA(height)      = device-resize-height.

DATA(touch)       = device-support-touch.
DATA(pointer)     = device-support-pointer.
DATA(retina)      = device-support-retina.
```

The short codes are constants of the interface, so a comparison does not
need the literal: `client->cs_device-os-ios`, `cs_device-browser-chrome`,
`cs_device-system-phone`, `cs_device-orientation-portrait`.

## Both Together

The top half reads the device model in the view, the bottom half is the same
information taken from ABAP:

```abap
CLASS zcl_sample_device DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    DATA mv_system  TYPE string.
    DATA mv_browser TYPE string.
    DATA mv_size    TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_device IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(device) = client->get( )-s_device.
      mv_system  = device-system.
      mv_browser = |{ device-browser-name } { device-browser-version }|.
      mv_size    = |{ device-resize-width } x { device-resize-height }|.

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:mvc`  v = `sap.ui.core.mvc`
              )->a( n = `xmlns:form` v = `sap.ui.layout.form`

              )->ele( `Page`
                  )->a( n = `title` v = `Device Model`

                  )->ele( n = `SimpleForm` ns = `form`
                      )->a( n = `title`    v = `From the view (frontend)`
                      )->a( n = `editable` b = abap_true

                      )->ele( n = `content` ns = `form`
                          )->tag( `Label`
                              )->a( n = `text` v = `width`
                          )->tag( `Text`
                              )->a( n = `text` v = `{device>/resize/width}`
                          )->tag( `Label`
                              )->a( n = `text` v = `phone`
                          )->tag( `Text`
                              )->a( n = `text` v = `{device>/system/phone}`

                      )->end(

                  )->end(

                  )->ele( n = `SimpleForm` ns = `form`
                      )->a( n = `title`    v = `From ABAP (backend)`
                      )->a( n = `editable` b = abap_true

                      )->ele( n = `content` ns = `form`
                          )->tag( `Label`
                              )->a( n = `text` v = `system`
                          )->tag( `Text`
                              )->a( n = `text` v = client->_bind( mv_system )
                          )->tag( `Label`
                              )->a( n = `text` v = `browser`
                          )->tag( `Text`
                              )->a( n = `text` v = client->_bind( mv_browser )
                          )->tag( `Label`
                              )->a( n = `text` v = `viewport`
                          )->tag( `Text`
                              )->a( n = `text` v = client->_bind( mv_size ) ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

The frontend half updates as the window is resized; the backend half is a
snapshot of the roundtrip that built the view.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Device Model: Phone, Tablet, Desktop (A) | [`Z2UI5_CL_SMP_APP_445`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_445.clas.abap) |

<!-- samples:end -->
