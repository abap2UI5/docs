---
outline: [2, 4]
description: Apps written the way you write a classic ABAP report - selection screen, WRITE list, ALV and the event blocks as methods - with the abap-cloud-gui add-on. It runs on ABAP Cloud and down to 7.02, and its samples run in the browser.
---
# Apps Written Like Reports

The [abap-cloud-gui](https://github.com/abap2UI5-addons/abap-cloud-gui) add-on
lets you write an abap2UI5 app like a classic report, without a UI5 view. Use it
where ABAP Cloud has no selection screen, no `WRITE` list and no
`CL_SALV_TABLE`; it also runs on NetWeaver down to 7.02. A class inheriting from
`z2ui5_cl_cgui_report` has the event blocks as methods and `PARAMETERS` and
`SELECT-OPTIONS` as attributes. `write( )`, `alv( )` and `message( )` are calls.

To convert the user interface of an existing report instead of writing a new
one, see [Migrating Classic Reports](/advanced/report_migration).

## Installing It

With abapGit, after abap2UI5 and the
[ui-toolkit](https://github.com/abap2UI5-addons/ui-toolkit) add-on: the tag
`1.153.0` of the [repository](https://github.com/abap2UI5-addons/abap-cloud-gui)
or later, `1.153.0-702` on NetWeaver 7.02 to 7.40. The package holds classes,
interfaces and the two tables of the variants and the layouts; nothing else is
set up.

What only a classic report has, such as dynpros, `READ LINE` and
`SET PARAMETER ID`, is in the subclass `z2ui5_cl_cgui_classic`. Inherit from it
when you need one of these. The older release v1.0.0 does not have that class.

## A First Report

```abap
CLASS zcl_hello DEFINITION PUBLIC
  INHERITING FROM z2ui5_cl_cgui_report
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    DATA p_name  TYPE string.
    DATA p_times TYPE i.

  PROTECTED SECTION.
    METHODS initialization REDEFINITION.
    METHODS selection_screen REDEFINITION.
    METHODS start_of_selection REDEFINITION.

  PRIVATE SECTION.
ENDCLASS.


CLASS zcl_hello IMPLEMENTATION.

  METHOD initialization.

    set_title( `Hello World Report` ).
    p_times = 3.

  ENDMETHOD.

  METHOD selection_screen.

    screen->parameter( val        = p_name
                       text       = `Your name`
                       obligatory = abap_true
        )->parameter( val  = p_times
                      text = `Lines` ).

  ENDMETHOD.

  METHOD start_of_selection.

    write( |Hello { p_name }!| )->uline( ).
    DO p_times TIMES.
      write( |Line { sy-index }| )->new_line( ).
    ENDDO.

  ENDMETHOD.

ENDCLASS.
```

Start it like any abap2UI5 app, `?app_start=zcl_hello`: the selection
screen comes up, **Execute** (F8) runs `start_of_selection( )` and shows
the list, **Back** (F3) returns to the selection screen.

- The fields of the selection screen have to be **public** attributes. Make the
  table you show with `alv( )` one as well: any other table is copied.
- Put the `AUTHORITY-CHECK` of the report into a redefinition of
  `authority_check( )`. The runtime calls it at the start and before every run;
  `abap_false` shows nothing but the message.
- `message( )` of type `E` does not leave the method, unlike the statement
  `MESSAGE`. Write `RETURN` after it.
- A popup does not wait for the answer. After **Yes** in `popup_to_confirm( )`,
  `at_user_command( )` runs with the `ucomm` you passed.

## The Parts of a Report

| Classic | In the class |
| --- | --- |
| `PARAMETERS`, `SELECT-OPTIONS` | public attributes, laid out in `selection_screen( )` with `screen->parameter( )`, `select_option( )`, `block_begin( )`, `radiobutton( )`, `checkbox( )`, `button( )` |
| `INITIALIZATION`, `AT SELECTION-SCREEN [OUTPUT, ON field]` | `initialization( )`, `at_selection_screen( )`, `at_selection_screen_output( )`, `at_selection_screen_on( field )` |
| `START-OF-SELECTION`, `END-OF-SELECTION` | `start_of_selection( )`, `end_of_selection( )` |
| `WRITE`, `ULINE`, `SKIP`, `HOTSPOT`, `HIDE` | `write( )` and the list it returns |
| `CL_SALV_TABLE` | `alv( table )` - columns from RTTI and the DDIC, sort, filter, totals, layouts, Excel export |
| `AT LINE-SELECTION`, `AT USER-COMMAND` | `at_line_selection( )`, `at_user_command( ucomm )` |
| `ON VALUE-REQUEST`, `ON HELP-REQUEST` | `at_value_request( field )`, `at_selection_screen_on_help( field )`; the F4 of the DDIC, search helps and CDS value helps come by themselves |
| `MESSAGE`, `POPUP_TO_CONFIRM` | `message( )`, `popup_to_confirm( )` |

Beside these, the runtime brings:

- selection variants on the server
- the last entries of a field
- a draft of a selection screen left without executing
- `SET` / `GET PARAMETER ID`
- `SUBMIT` and `CALL TRANSACTION` between report classes
- dynpros of fields
- stand-ins of the SAP GUI controls
- intent navigation in the Fiori launchpad

The repository's
[README](https://github.com/abap2UI5-addons/abap-cloud-gui#readme) is the
reference for all of it.

## Trying It in the Browser

The samples of the add-on run on its own page,
[abap2ui5-addons.github.io/abap-cloud-gui](https://abap2ui5-addons.github.io/abap-cloud-gui/).
It shows each classic report beside the class report2UI5 writes from it, and
that class running as an abap2UI5 app. Paste a report of your own there to
convert and start it the same way. The
[abap2UI5 playground](https://abap2ui5.github.io/browser-playground/) does not
carry the add-on.

In a system, the samples are part of the package. A complete flight report with
a selection screen, an ALV grid, a classic list and a drilldown is
`?app_start=z2ui5_cl_cgui_app_smp_05`.
