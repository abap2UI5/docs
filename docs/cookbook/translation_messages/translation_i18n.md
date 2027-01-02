---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_519
description: Translation in abap2UI5 - text elements, message classes and data element labels in the logon language instead of i18n files, which language the backend and the UI5 frontend each use, and translated view literals.
---
# Translation

Translate an app with the ABAP tools: text elements, message classes or data
element descriptions. They replace the i18n files of a standard UI5 app.

## Which Language

Backend and frontend each have a language:

- The **backend** uses the SAP logon language, `sy-langu`, for every text on
  this page. The URL parameter `sap-language` overrides it per start.
- The **UI5 frontend** has a locale for date and number formats, the calendar
  and the built-in control texts (*Search*, *Cancel*, the month names). It
  follows `sap-language` when the URL has it. Without that parameter, set it
  with the URL parameter `sap-ui-language` or the bootstrap attribute
  `data-sap-ui-language`; with none of them, the browser decides.

[Logon Language](/configuration/setup/logon_language) shows how to set both.

## Text Element
Write the text as a literal with the id of a text symbol of the class, and
translate the symbol with the standard tools:
```abap
DATA(lv_msg_translated) = 'this is a translatable message in english'(001).
client->message_box_display( lv_msg_translated ).
```

Create the symbol in the text elements of the class, in SE24 or ADT, and
translate it with transaction SE63. If the class has no texts in the logon
language, the literal from the source is shown. To check a language, start the
app with `sap-language=DE`.

## Messages
Message classes translate messages and keep the translations in one place:
```abap
MESSAGE ID `NET` TYPE `I` NUMBER `001` INTO DATA(lv_msg_translated).
client->message_box_display( lv_msg_translated ).
```

## View Literals

Write translated titles, labels and button texts into the view with `t`. This
parameter escapes the value, so a brace in a translation is not read as a
binding:

```abap
)->ele( `Page`
    )->a( n = `title` t = |{ 'Invoices'(002) }|

    )->tag( `Label`
        )->a( n = `text` t = lcl_help=>get_data_element_text( `PRODUCT` )-short
    )->tag( `Button`
        )->a( n = `text`  t = |{ 'Read'(003) }|
        )->a( n = `press` v = client->_event( `READ` ) ).
```

A text element is a character literal and `t` is a `string`. Passed directly,
the class does not compile on a system (*not type-compatible with formal
parameter*), although the checks without a system pass. Put it in a string
template, or assign it to a `string` variable first.

The texts are read when the view is built, so each user gets the view in their
logon language. `Z2UI5_CL_SMP_APP_519` is a whole page written this way.

## Numbers and Dates

Bind the raw ABAP value and let a UI5 type such as `sap.ui.model.type.Currency`
or `Date` format it. The frontend locale then decides between `1.234,56` and
`1,234.56`, or `15.01.2024` and `1/15/2024`. A value formatted in ABAP keeps the
notation of the backend, and an editable field cannot be read back.
[Formatter](/cookbook/model/formatter) has the pattern per ABAP type.

## Data Element
The helper class below reads the short, medium and long descriptions of a data
element (DD04T). It tries `cl_abap_elemdescr` and `GET_DDIC_FIELD` first. If
that fails, for example in ABAP Cloud, it uses the XCO library
(`XCO_CP_ABAP_DICTIONARY`). The method calls are dynamic, so the code also
compiles on systems without XCO:

::: code-group

```abap
DATA(ls_product_label) = lcl_help=>get_data_element_text( `PRODUCT` ).
client->message_box_display( |{ ls_product_label-short }: 100 | ).
```

```abap [lcl_help]
CLASS lcl_help DEFINITION
  CREATE PUBLIC.

  PUBLIC SECTION.

    TYPES:
      BEGIN OF ty_s_data_element_text,
        header TYPE string,
        short  TYPE string,
        medium TYPE string,
        long   TYPE string,
      END OF ty_s_data_element_text.

    CLASS-METHODS get_data_element_text
      IMPORTING
        i_data_element_name TYPE string
      RETURNING
        VALUE(result)       TYPE ty_s_data_element_text.

ENDCLASS.

CLASS lcl_help IMPLEMENTATION.

  METHOD get_data_element_text.

    DATA ddic_ref     TYPE REF TO data.
    DATA data_element TYPE REF TO object.
    DATA content      TYPE REF TO object.
    DATA: BEGIN OF ddic,
            reptext   TYPE string,
            scrtext_s TYPE string,
            scrtext_m TYPE string,
            scrtext_l TYPE string,
          END OF ddic.
    DATA exists TYPE abap_bool.
    " the shape of if_xco_dtel_content=>ts_field_label - a label is a text
    " and its length, not a string
    DATA: BEGIN OF label,
            text   TYPE c LENGTH 60,
            length TYPE n LENGTH 2,
          END OF label.
    " ...and a name is the CHAR30 sxco_ad_object_name, which a dynamic call
    " does not convert a string into
    DATA object_name TYPE c LENGTH 30.

    DATA(data_element_name) = i_data_element_name.

    TRY.
        cl_abap_typedescr=>describe_by_name( `T100` ).

        DATA(struct_descr) = CAST cl_abap_structdescr( cl_abap_structdescr=>describe_by_name( `DFIES` ) ).

        CREATE DATA ddic_ref TYPE HANDLE struct_descr.
        ASSIGN ddic_ref->* TO FIELD-SYMBOL(<ddic>).
        ASSERT sy-subrc = 0.

        cl_abap_elemdescr=>describe_by_name( EXPORTING  p_name      = data_element_name
                                             RECEIVING  p_descr_ref = DATA(lo_typedescr)
                                             EXCEPTIONS OTHERS      = 1 ).
        IF sy-subrc <> 0.
          RETURN.
        ENDIF.

        DATA(data_descr) = CAST cl_abap_datadescr( lo_typedescr ).

        CALL METHOD data_descr->(`GET_DDIC_FIELD`)
          RECEIVING
            p_flddescr   = <ddic>
          EXCEPTIONS
            not_found    = 1
            no_ddic_type = 2
            OTHERS       = 3.
        IF sy-subrc <> 0.
          RETURN.
        ENDIF.

        ddic = CORRESPONDING #( <ddic> ).
        result-header = ddic-reptext.
        result-short  = ddic-scrtext_s.
        result-medium = ddic-scrtext_m.
        result-long   = ddic-scrtext_l.

      CATCH cx_root.
        TRY.
            DATA(xco_cp_abap_dictionary) = `XCO_CP_ABAP_DICTIONARY`.
            object_name = data_element_name.
            CALL METHOD (xco_cp_abap_dictionary)=>(`DATA_ELEMENT`)
              EXPORTING
                iv_name         = object_name
              RECEIVING
                ro_data_element = data_element.

            CALL METHOD data_element->(`IF_XCO_AD_DATA_ELEMENT~EXISTS`)
              RECEIVING
                rv_exists = exists.

            IF exists = abap_false.
              RETURN.
            ENDIF.

            CALL METHOD data_element->(`IF_XCO_AD_DATA_ELEMENT~CONTENT`)
              RECEIVING
                ro_content = content.

            CALL METHOD content->(`IF_XCO_DTEL_CONTENT~GET_HEADING_FIELD_LABEL`)
              RECEIVING
                rs_heading_field_label = label.
            result-header = label-text.

            CALL METHOD content->(`IF_XCO_DTEL_CONTENT~GET_SHORT_FIELD_LABEL`)
              RECEIVING
                rs_short_field_label = label.
            result-short = label-text.

            CALL METHOD content->(`IF_XCO_DTEL_CONTENT~GET_MEDIUM_FIELD_LABEL`)
              RECEIVING
                rs_medium_field_label = label.
            result-medium = label-text.

            CALL METHOD content->(`IF_XCO_DTEL_CONTENT~GET_LONG_FIELD_LABEL`)
              RECEIVING
                rs_long_field_label = label.
            result-long = label-text.

          CATCH cx_root.
        ENDTRY.
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
```

:::

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basics VII — Translatable Texts (Text Elements) | [`Z2UI5_CL_SMP_APP_519`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_519.clas.abap) |

<!-- samples:end -->
