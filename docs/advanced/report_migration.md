---
outline: [2, 4]
description: Converting a classic ABAP report - selection screen, event blocks, WRITE list, ALV - into an abap2UI5 app with report2UI5 of the abap-cloud-gui add-on.
---
# Migrating Classic Reports

**report2UI5** turns the user interface of a classic report - selection screen,
`WRITE` list, ALV grid - into an abap2UI5 app. The result is a class of the
[abap-cloud-gui](https://github.com/abap2UI5-addons/abap-cloud-gui) add-on,
which keeps the programming model of a report: the event blocks are methods,
`write( )`, `alv( )` and `message( )` are calls
([Apps Written Like Reports](/advanced/report_style)).

::: info Needs the main branch of abap-cloud-gui
The generated class inherits from `z2ui5_cl_cgui_classic`, which release 1.0.0
does not have. Install the `main` branch of the add-on on the target system,
after abap2UI5 and
[ui-toolkit](https://github.com/abap2UI5-addons/ui-toolkit) (NetWeaver 7.02 to
7.40: the `702` branches). Release 1.0.0 carries an earlier converter with a
different scope, `npm run report2cloud`.
:::

**It converts the user interface and nothing else.** The selection screen,
the event blocks, the list, the ALV, the messages and the popups become the
calls of abap-cloud-gui. The logic of the report - its database access, the
function modules and classes it calls, native SQL, batch input, background
jobs - is copied as it is written. Whether that logic runs on the target
system is up to you: the converter does not check whether a table or an API
is released, and replaces nothing by a successor.

The same report always gives the same class, and the converter **refuses rather
than guesses**: a part of the user interface that has no counterpart in a
browser app is reported with file, line and column, and no class is written.

## Running it

Without installing anything: paste the report into the converter on the
[add-on's page](https://abap2ui5-addons.github.io/abap-cloud-gui/), which runs
in the browser. In VS Code, the
[abap2UI5 extension](/advanced/vscode#migrating-a-classic-report) converts a
`.prog.abap` file from its context menu.

### From the command line

report2UI5 is part of the add-on's repository and not on npm. It reads the
report as abapGit serializes it:

```sh
git clone https://github.com/abap2UI5-addons/abap-cloud-gui
cd abap-cloud-gui && npm ci
npm run report2ui5 -- ../my-repo/src/zflights.prog.abap --out ../my-repo/src
```

The options:

- `--class` names the class (default: `zflights` becomes `zcl_flights`).
- `--out` is the output folder (default: the current one).
- `--includes` points at the folder of the report's includes when their
  `.prog.abap` files do not lie beside the source.
- `--texts` points at the report's `.prog.xml` when it does not lie beside the
  source.
- `--deps` points at the folder of another repository whose classes and DDIC
  objects the report uses; it only reads their types. Repeat it per repository.
  The report's own repository is always read.
- `--check` lints the result with abaplint for 7.50 (needs git and network).
- `--partial` writes the class even when statements were refused, with those
  statements marked.

The exit code is 0 when the report was converted, 1 for a wrong call and 2 when
something was refused.

What it writes is abapGit format, ready to pull:

| File | What it is |
| --- | --- |
| `<class>.clas.abap` | the report class |
| `<class>.clas.xml` | its abapGit metadata file, described with the title of the report |
| `<class>.clas.locals_def.abap`, `.locals_imp.abap` | the local classes and interfaces of the report, if it has any |
| `<class>.migration.md` | the [migration report](#the-migration-report), written after a refusal as well |

The selection texts, the text symbols and the title live in the text pool, not
in the source. abapGit writes them into `<report>.prog.xml`. With that file the
class gets the real texts, without it placeholders and a TODO for each.

### From an AI agent: `migrate_report`

The [MCP server](/advanced/mcp_server) (1.1.0 or later) runs report2UI5 as a
tool, from an abap-cloud-gui checkout (`ABAP_CLOUD_GUI_HOME`, or a sibling
`../abap-cloud-gui`, with `npm ci` done):

| Input | What it is |
| --- | --- |
| `source` | the report source, as in `<report>.prog.abap` |
| `texts_xml` | optional: the report's `.prog.xml`, for the real selection texts and text symbols |
| `class_name` | optional: the class to generate |
| `partial` | optional: on refusals, still return the draft class with the refused statements marked |
| `deploy` | optional: also deploy the class into the local sandbox and start it |

The answer carries the generated files, the migration report and the refusals
with `file:row:col`. With `deploy: true` the class is written into the sandbox
together with the add-on's runtime and the popups it calls, and the backend is
built. The answer then also carries the
[agent snapshot](/advanced/agents#what-an-agent-sees-the-snapshot) of the
selection screen. `app_act` with `CGUI_EXECUTE` runs the report from there. The
database tables the report reads are not in the local backend: the selection
screen runs, a run that reads them does not.

## Before and after

A short flight list with a select-option, a drilldown and a message (the type
`ty_flight` is left out):

```abap
REPORT zr2c_02_flights MESSAGE-ID zr2c.
TABLES sflight.
DATA: gt_flight TYPE STANDARD TABLE OF ty_flight, gs_flight TYPE ty_flight.

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-001.
PARAMETERS: p_carrid LIKE sflight-carrid OBLIGATORY DEFAULT 'LH'.
SELECT-OPTIONS: s_fldate FOR sflight-fldate.
SELECTION-SCREEN END OF BLOCK b1.

INITIALIZATION.
  s_fldate-sign = 'I'. s_fldate-option = 'BT'.
  s_fldate-low = sy-datum. s_fldate-high = sy-datum + 90.
  APPEND s_fldate.

START-OF-SELECTION.
  SELECT carrid connid fldate FROM sflight INTO TABLE gt_flight
    WHERE carrid = p_carrid AND fldate IN s_fldate.
  LOOP AT gt_flight INTO gs_flight.
    WRITE: / gs_flight-carrid HOTSPOT, gs_flight-connid, gs_flight-fldate.
    HIDE: gs_flight-carrid, gs_flight-connid.
  ENDLOOP.

AT LINE-SELECTION.
  MESSAGE i003 WITH gs_flight-carrid gs_flight-connid.
```

becomes, abbreviated (the full class is in the converter's
[test snapshots](https://github.com/abap2UI5-addons/abap-cloud-gui/tree/main/tools/report2ui5/test/snapshots/zr2c_02_flights)):

```abap
CLASS z2ui5_cl_cgui_r2c_02 DEFINITION PUBLIC
  INHERITING FROM z2ui5_cl_cgui_classic
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    " global data of the report
    DATA:
      gt_flight TYPE STANDARD TABLE OF ty_flight WITH DEFAULT KEY,
      gs_flight TYPE ty_flight.

    " selection screen
    DATA p_carrid TYPE sflight-carrid.
    DATA s_fldate TYPE RANGE OF sflight-fldate.
  ...
  METHOD initialization.

    DATA ls_s_fldate LIKE LINE OF s_fldate.

    set_title( `Flights of an Airline` ).
    p_carrid = 'LH'.

    ls_s_fldate-sign   = 'I'.
    ...
    APPEND ls_s_fldate TO s_fldate.

  ENDMETHOD.

  METHOD selection_screen.

    screen->block_begin( `Flights`
        )->parameter( val        = p_carrid
                      obligatory = abap_true
        )->select_option( val  = s_fldate
                          text = `Flight date`
        )->block_end( ).

  ENDMETHOD.

  METHOD start_of_selection.

    SELECT carrid, connid, fldate
      FROM sflight
      WHERE carrid = @p_carrid
        AND fldate IN @s_fldate
      ORDER BY PRIMARY KEY
      INTO TABLE @gt_flight.
    LOOP AT gt_flight INTO gs_flight.
      new_line(
          )->write( val     = gs_flight-carrid
                    hotspot = abap_true
          )->write( gs_flight-connid
          )->write( gs_flight-fldate ).
      list( )->hide_field( name = `GS_FLIGHT-CARRID`
                           val  = gs_flight-carrid
          )->hide_field( name = `GS_FLIGHT-CONNID`
                         val  = gs_flight-connid ).
    ENDLOOP.

  ENDMETHOD.

  METHOD at_line_selection.

    MESSAGE i003(zr2c) WITH gs_flight-carrid gs_flight-connid INTO DATA(lv_message).
    message( text = lv_message
             type = `I` ).

  ENDMETHOD.
```

What changed:

- The class inherits from `z2ui5_cl_cgui_classic`, a subclass of
  `z2ui5_cl_cgui_report` with what only a classic report has.
- The texts come from the text pool.
- The `SELECT` is in the strict syntax and sorted by the primary key.
- `HIDE` keeps its fields with the line, and the runtime writes them back before
  `at_line_selection( )` runs.
- The short `MESSAGE i003` names its message class, because a class has no
  `MESSAGE-ID`.

The `SELECT` still reads `SFLIGHT`, and the message class is still `ZR2C`:
whether both exist on the target system is yours to check.

## What it converts

The whole mapping, construct by construct, is the table in the converter's
[README](https://github.com/abap2UI5-addons/abap-cloud-gui/blob/main/tools/report2ui5/README.md#the-mapping).
In short:

| Classic | abap-cloud-gui |
| --- | --- |
| `PARAMETERS`, `SELECT-OPTIONS`, `RANGES` | public attributes and `screen->parameter( )` / `select_option( )`, with `OBLIGATORY`, `DEFAULT`, `MODIF ID`, checkboxes and radio button groups |
| `SELECTION-SCREEN` blocks, lines, comments, push buttons | `block_begin( )`, `line_begin( )`, `comment( )`, `button( )` |
| `INITIALIZATION`, `AT SELECTION-SCREEN [OUTPUT / ON / ON VALUE-REQUEST]`, `START-OF-SELECTION`, `END-OF-SELECTION`, `TOP-OF-PAGE`, `AT LINE-SELECTION`, `AT USER-COMMAND` | methods named after them — `initialization( )`, `at_selection_screen_output( )`, `at_value_request( )`, `start_of_selection( )`, `at_line_selection( )`, … |
| `LOOP AT SCREEN` … `MODIFY SCREEN` in `AT SELECTION-SCREEN OUTPUT` | `screen->loop_at_screen( )` and `modify_screen( )` |
| `WRITE`, `FORMAT`, `ULINE`, `SKIP`, `NEW-PAGE`, `HIDE` | the list: `write( )`, `new_line( )`, `uline( )`, colors, hotspots |
| `CL_SALV_TABLE`, `REUSE_ALV_GRID_DISPLAY` with a field catalog | `alv( )` with title, column texts, hidden columns and line selection |
| `cl_gui_alv_grid` in a container | `alv( )`; a grid in a local class becomes the stand-in `z2ui5_cl_cgui_alv_grid` with the same methods |
| the containers, text editor, HTML viewer, toolbar, picture and trees of the SAP GUI | stand-in classes, `z2ui5_cl_cgui_textedit` for `cl_gui_textedit` and so on |
| a dynpro of fields with its PBO and PAI modules, `TABSTRIP`, `CALL SUBSCREEN` and `TABLEVIEW` controls | `call_screen( )`, the screen as `dynpro_screen( )`, the modules as methods; read from the `.prog.xml` |
| `SET PF-STATUS`, `SET TITLEBAR` | `set_pf_status( )`, `set_title( )`, read from the `.prog.xml` |
| `POPUP_TO_CONFIRM`, `POPUP_TO_DECIDE`, `POPUP_GET_VALUES` | `popup_to_decide( )`, `popup_get_values_sval( )`; the statements after the call move into a method that runs with the answer |
| `SUBMIT`, `CALL TRANSACTION` | `submit( )` and `call_transaction( )`, which start a converted report class |
| `GUI_UPLOAD`, `GUI_DOWNLOAD`, `cl_gui_frontend_services` | `z2ui5_cl_cgui_frontend`, an upload or download of the browser |
| `MESSAGE` in all its forms | `message( )`, with the message class still the source of the text |
| `F4IF_INT_TABLE_VALUE_REQUEST` in an F4 | `value_help_popup( )` |
| `FORM` / `PERFORM` | private methods; a `USING` parameter the FORM writes to becomes `CHANGING` |
| local classes and interfaces | local types of the class; a method that uses a global, a FORM or the list reaches it through the report instance, `lcl_r2c=>app` |
| global data | public attributes; Back from the list gives them the values they had after `initialization( )`, as the classic report started every run afresh |
| ABAP SQL | strict mode, host variables escaped with `@`, `ORDER BY PRIMARY KEY` added to a `SELECT` from one table without an order; the tables stay as they are |
| native SQL, batch input, `GENERATE SUBROUTINE POOL`, `SUBMIT ... VIA JOB` | copied as written - no part of the user interface |
| everything else | copied as written, comments included |

## What it refuses

Each of these stops the conversion. One run lists all of them, with
`file:row:col` and the reason. In short - the
[full list](https://github.com/abap2UI5-addons/abap-cloud-gui/blob/main/tools/report2ui5/docs/refusals.md)
shows for each the rewrite in the report that unblocks it:

| Construct | Why |
| --- | --- |
| a dynpro beyond the ones above: another custom control, `CALL SUBSCREEN` of another program, a screen number in a variable | no counterpart in a browser app |
| `READ LINE`, `MODIFY LINE` outside of `AT LINE-SELECTION` or of another list level, `SCROLL LIST`, `NEW-PAGE PRINT ON` | the list has no scroll position or print control |
| `LEAVE TO LIST-PROCESSING`, `LEAVE TO TRANSACTION` | the list is shown after `start_of_selection( )`; there is no transaction to go to |
| `NODES`, `GET`, `REJECT` | logical databases bring a selection screen of their own |
| `PERFORM` into another program | only the report's own FORMs become methods |
| the SAP GUI controls without a stand-in, other `REUSE_ALV_*` and `LVC_*` modules | no counterpart |
| a local class whose definition names a global variable of the report (`LIKE gs_x`) | the definition cannot reach the attributes of the generated class |
| OLE, kernel calls, `EDITOR-CALL` | SAP GUI desktop integration |

## The migration report

Next to the class, `<class>.migration.md` lists the refusals, the TODOs,
abaplint's findings (with `--check`), what was not carried over, and every
mapped construct with its line in the report.

## What is left to you

- **The logic of the report.** It still reads the tables and calls the APIs
  it read and called before, and may use native SQL, batch input or background
  jobs. On ABAP Cloud only released objects are allowed - replace what is not
  released yourself.
- **Authorization checks.** They are copied to where they stood, and a check in
  `INITIALIZATION` does not run on every Execute. Move it into
  `authority_check( )`, which the runtime calls at the start and before every
  run.
- **The TODOs of the migration report**, for example a selection text missing
  without the `.prog.xml`.
- **Some behavior is approximated.** `WRITE` keeps its positions and lengths,
  but not every format addition. A `TOP-OF-PAGE` header is written once and
  repeated on every page: the page number changes, any other field keeps the
  value of the first page. `STOP` in a FORM becomes a `RETURN` that leaves only
  the method, with a TODO. The ALV grid lays itself out and has its own toolbar.
  The migration report lists, per class, what was not carried over.
- **A test on your system.** The converter's own tests lint every class they
  generate for 7.50 and 7.02 and operate it in abap2UI5's Node runtime. No run
  on an SAP system is documented.

## Next Steps

- [abap-cloud-gui](https://github.com/abap2UI5-addons/abap-cloud-gui) — the
  add-on the converted class runs on, and how to install it
- [MCP Server](/advanced/mcp_server) — `migrate_report` and the sandbox it
  deploys into
- [Agent-Operable Apps](/advanced/agents) — operating the converted report
  through its screen
- [#33 When the API Is Not Released](https://abap2ui5.github.io/docs-insights/33-when-the-api-is-not-released/){target="_self"}
  — what to do about the tables and APIs of the logic on ABAP Cloud
