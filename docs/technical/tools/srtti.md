---
outline: [2, 4]
description: S-RTTI is how abap2UI5 serializes the data references of an app instance into the draft - every TYPE REF TO data attribute travels with its runtime type. It ships as a mirrored copy under z2ui5_cl_ui5_srt_* that app code does not call.
---
# S-RTTI

A public `TYPE REF TO data` attribute of your app keeps its data and its runtime type from one roundtrip to the next, like any typed attribute. You do nothing for it; the S-RTTI copy inside abap2UI5 does it.

Between two roundtrips abap2UI5 serializes the whole app instance into a draft row and reads it back for the next `main( )` (see [Life Cycle](/cookbook/event_navigation/life_cycle#check-on-event-fires-once-per-roundtrip)). The standard transformation that does it, `CALL TRANSFORMATION id`, writes an attribute by its declared type. A data reference has none that helps: `TYPE REF TO data` says nothing about the table or structure behind it, and a type created at runtime with `cl_abap_tabledescr=>create( )` exists nowhere a transformation could look it up.

The framework ships [S-RTTI](https://github.com/sandraros/S-RTTI) for that gap. It wraps the RTTS type description of a data object in a serializable object, so type and data are written together and the data object is rebuilt from both.

## What the Serializer Does

Before the draft is written, `z2ui5_cl_ui5_srv_model_db` walks the public attributes of the app instance (`main_attri_db_save_srtti`). Every attribute whose type kind is a data reference is treated the same way, whether it points at a DDIC type or at one created at runtime:

1. The target the reference points at is described once.
2. The table, structure or elementary value behind it is serialized through S-RTTI — type description and data as one pair — into the attribute's row of the framework's attribute table.
3. The reference itself is cleared on the live instance, so the standard transformation that follows sees an initial reference and writes nothing for it.
4. On the next roundtrip the draft is read, every S-RTTI pair is parsed back, a data object of the described type is created and the attribute is pointed at it again (`main_attri_db_load`). The instance that goes on rendering in the same roundtrip gets its original references back untouched (`main_attri_reattach`).

So a `TYPE REF TO data` attribute survives a roundtrip like any typed one, and `_bind( )` on the table behind it works as on a declared one:

<!-- playground: no Run button — describe_by_name is a DDIC lookup, and there is no DDIC in the browser -->
```abap
CLASS zcl_sample_srtti DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mr_tab TYPE REF TO data.

  PROTECTED SECTION.
    DATA client TYPE REF TO z2ui5_if_client.
    METHODS view_display.

  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_srtti IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    me->client = client.

    IF client->check_on_init( ).
      " a table type that exists only at runtime: the line type is read
      " from the DDIC by name, the table type built from it
      DATA(lo_struct) = cl_abap_structdescr=>describe_by_name( `USR01` ).
      DATA(lo_table)  = cl_abap_tabledescr=>create(
                            p_line_type  = CAST #( lo_struct )
                            p_table_kind = cl_abap_tabledescr=>tablekind_std
                            p_unique     = abap_false ).
      CREATE DATA mr_tab TYPE HANDLE lo_table.

      FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
      ASSIGN mr_tab->* TO <tab>.
      SELECT * FROM usr01 INTO TABLE @<tab> UP TO 10 ROWS.

      view_display( ).
    ELSEIF client->check_on_navigated( ).
      view_display( ).
    ENDIF.

  ENDMETHOD.

  METHOD view_display.

    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    ASSIGN mr_tab->* TO <tab>.

    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`     v = `sap.m`
            )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

            )->ele( `Page`
                )->a( n = `title` v = `Users`

                )->ele( `List`
                    )->a( n = `items` v = client->_bind( <tab> )

                    )->ele( `items`
                        )->tag( `StandardListItem`
                            )->a( n = `title` v = `{BNAME}` ).

    client->view_display( view->stringify( ) ).

  ENDMETHOD.
ENDCLASS.
```

The table type is rebuilt from the draft on every roundtrip; the app never names it again after the init branch.

## Limits

- **Object references do not go through S-RTTI.** The walk handles data references only; a `TYPE REF TO` a class or an interface is left to the standard transformation. An instance of a class that implements `if_serializable_object` is written with the draft. Any other comes back initial on the next roundtrip, without an error: recreate it in `main( )`.
- **Only public attributes are walked.** Declare a `TYPE REF TO data` attribute in the `PUBLIC SECTION`; `APP_SERIALIZATION_ERROR` names this as the first thing to check.
- **The attribute must not be `READ-ONLY`.** The framework detaches the reference for the draft and has to write it back. A filled one ends the roundtrip with `APP_SERIALIZATION_ERROR - the data reference '…' is READ-ONLY`.
- **A type S-RTTI does not know raises `z2ui5_cx_ui5_srt`.** Elementary types, structures, tables, references, classes and interfaces are described; any other type kind — one a future ABAP release adds — ends the save with that exception.
- **A dictionary type is resolved by name on the way back.** S-RTTI stores the absolute name of a dictionary type and describes it again on load. So a draft written before a change to the DDIC object is read back against the changed definition, or cannot be read at all.
- **A reference to a reference** (`MR_REF->*` is itself `TYPE REF TO data`) is reached through its parent; a longer chain is not followed.

## Integration

S-RTTI ships under the `z2ui5` namespace and installs with abap2UI5. The classes carry the `z2ui5_cl_ui5_srt_*` prefix (for example `z2ui5_cl_ui5_srt_data`) and sit in `src/00/02`: a **vendored copy** for the framework's own serializer, outside the released API, like the [ajson](/technical/tools/ajson) copy next to it. Do not call them from app code — the abap2UI5 linter reports such a call as `non-released-api`; an app that needs S-RTTI itself installs its own copy of the project.

## Updates

S-RTTI updates and bug fixes reach abap2UI5 through the [mirror-srtti](https://github.com/abap-util/mirror-srtti) repository of [`abap-util`](https://github.com/abap-util/technical-api), which renames S-RTTI to the `zabaputil_` prefix and applies its local patches. Once a month a GitHub Actions workflow of the framework takes the classes from `abap-util`, renames them to its own names (`zabaputil_cl_util_srt_type` becomes `z2ui5_cl_ui5_srt_type`) and opens a pull request with the difference.
