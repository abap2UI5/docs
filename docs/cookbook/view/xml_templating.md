---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_173
  - z2ui5_cl_smp_app_176
description: XML templating in abap2UI5 - UI5's template:repeat, template:if and template:with driven from bound ABAP data, a form generated from a meta model, and when to re-render.
---
# XML Templating

XML Templating lets the **data decide which controls a view has**: one column
per row of a field catalog, one input per field of a meta model. Most apps do
not need it. Check here first:

| What you want | What to use |
| --- | --- |
| a control that exists only under a condition | an ABAP `IF` around the builder call |
| one control per row of an internal table | an ABAP `LOOP` that calls the builder for each row |
| a value shown or hidden while the app runs | a bound `visible` property, see [Binding](/cookbook/model/binding) |
| rows of a table | a normal table binding, see [Tables](/cookbook/model/tables) |
| the columns of a table, or the fields of a form, taken from data **and expanded by UI5 in the view** | XML Templating, this page |

The first four rows are plain ABAP and plain binding, easier to write and to
debug. For templating, start with the complete app in
[The Whole Thing, Runnable](#the-whole-thing-runnable).

XML Templating is a **UI5 preprocessor feature**. The UI5 runtime expands the instructions of the `template` XML namespace — `template:repeat`, `template:if`, `template:then`, `template:elseif`, `template:else`, `template:with` — into plain XML *before* the control tree is created. The view builder writes these instructions, so ABAP data drives the expansion.

It is the technique behind **metadata-driven** UIs. The input of the expansion is a *meta model*: data about the view (which columns a table has, which fields of which type a form shows), not the data the controls display. A UI5 app hands the preprocessor the OData meta model of its service; in abap2UI5 the meta model is plain ABAP data bound like any other attribute (see [Meta Model](#meta-model-a-form-from-a-field-catalog)).

UI5 references:
[XML Templating](https://ui5.sap.com/#/topic/5ee619fc1370463ea674ee04b65ed83b),
[`template:repeat`](https://ui5.sap.com/#/topic/512e545ba66f4214ba0de1eb56f319e1),
[`template:if`](https://ui5.sap.com/#/topic/fc185952184c48618ef46306a1517f8c).

## How It Works

Templating happens **once**, at view instantiation, against a JSON model. The preprocessor walks the XML, evaluates each `template:` instruction against that model, and replaces the instruction with the resulting XML. After that the control tree is built from the expanded XML and normal data binding takes over.

Two consequences:

- **Expansion is build-time.** A `template:repeat` over an internal table produces a fixed number of controls; the expanded XML is what UI5 renders.
- **Data changes do not re-template.** If the data driving the template changes, the expansion stays as is. To pick up the change, rebuild the view with `view_display` — see [Re-rendering](#re-rendering).

abap2UI5 sets up the templating model: every variable bound with `client->_bind( ... )` is reachable inside templates via the `template>` model prefix:

| ABAP binding                       | Path inside templates       |
| ---------------------------------- | --------------------------- |
| `client->_bind( mt_layout )`       | `{template>/MT_LAYOUT}`     |
| `client->_bind( mv_flag )`    | `{template>/MV_FLAG}`    |

**A variable that is not bound is not in the model.** A `template:repeat` over it then produces no controls, and no error appears. So call `client->_bind( )` for every variable a template reads, even where the result is not needed.

The `template>` model is the templating engine's view of the data — distinct from the default model used by runtime bindings like `{MT_DATA}`.

Templating runs in the main view and in nested views. A popup or a popover is a fragment, which the frontend builds without the preprocessor, so `template:` instructions are not expanded there.

## `template:repeat` — Loops

`template:repeat` clones its children once per row of the bound list. Use it when the **structure** of the view (e.g. which columns a table has) depends on data:

```abap
mt_layout = VALUE #( ( fname = `NAME` merge = `false` visible = `true`  )
                     ( fname = `DATE` merge = `false` visible = `true`  )
                     ( fname = `AGE`  merge = `false` visible = `false` ) ).
client->_bind( mt_layout ).

view->ele( `Table`
    )->a( n = `items` v = client->_bind( mt_data )

    )->ele( `columns`
        )->ele( n = `repeat` ns = `template`
            )->a( n = `list` v = `{template>/MT_LAYOUT}`
            )->a( n = `var`  v = `L0`

            )->ele( `Column`
                )->a( n = `mergeDuplicates` v = `{L0>MERGE}`
                )->a( n = `visible`         v = `{L0>VISIBLE}`

                )->tag( `Text`
                    )->a( n = `text` v = `{L0>FNAME}`
            )->end(
        )->end(
    )->end(

    )->ele( `items`
        )->ele( `ColumnListItem`
            )->ele( `cells`
                )->ele( n = `repeat` ns = `template`
                    )->a( n = `list` v = `{template>/MT_LAYOUT}`
                    )->a( n = `var`  v = `L1`

                    )->tag( `ObjectIdentifier`
                        )->a( n = `text` v = `{= '{' + ${L1>FNAME} + '}' }` ).
```

Notes on the snippet:

- `list` is the binding path that drives the loop; `var` is the alias used inside the loop body (here `L0` for the column headers, `L1` for the cells). `template` is an element namespace like any other: the builder needs only `ns = template` on the element, and the prefix is declared once on the view's root: ``xmlns:template = `http://schemas.sap.com/sapui5/extension/sap.ui.core.template/1` ``.
- Inside the loop, `{L0>FNAME}` is a templating-time read — it ends up as the literal string `NAME`/`DATE`/`AGE` in the expanded XML.
- `{= '{' + ${L1>FNAME} + '}' }` is an [expression binding](https://ui5.sap.com/#/topic/daf6852a04b44d118963968a1239d2c0) that **constructs another binding string at templating time**. With `L1>FNAME = NAME` it expands to `text="{NAME}"`, which becomes a normal runtime binding against the row of `mt_data`. This is the standard pattern for templated tables: outer loop builds the columns, inner loop builds the cells, expression binding wires each cell to the right field of the row.
- `list` is a list binding like any other, so it takes the binding-info form too: `{path: '...', startIndex: 0, length: 2}` cuts the loop to a slice of the table — see [Meta Model](#meta-model-a-form-from-a-field-catalog) below.

## The Whole Thing, Runnable

The fragments above as one view: three rows of data, three columns built by
the outer loop, each cell bound to its field by the inner one:

```abap
CLASS zcl_sample_templating DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    TYPES:
      BEGIN OF ty_s_layout,
        fname   TYPE string,
        merge   TYPE string,
        visible TYPE string,
      END OF ty_s_layout.

    TYPES:
      BEGIN OF ty_s_row,
        name TYPE string,
        date TYPE string,
        age  TYPE string,
      END OF ty_s_row.

    DATA mt_layout TYPE STANDARD TABLE OF ty_s_layout WITH EMPTY KEY.
    DATA mt_data   TYPE STANDARD TABLE OF ty_s_row    WITH EMPTY KEY.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_templating IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      mt_layout = VALUE #( ( fname = `NAME` merge = `true`  visible = `true` )
                           ( fname = `DATE` merge = `false` visible = `true` )
                           ( fname = `AGE`  merge = `false` visible = `true` ) ).

      mt_data = VALUE #( ( name = `Alice` date = `2026-01-15` age = `34` )
                         ( name = `Bob`   date = `2026-02-03` age = `28` )
                         ( name = `Cleo`  date = `2026-03-21` age = `41` ) ).

      " puts mt_layout into the model the template reads
      client->_bind( mt_layout ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`          v = `sap.m`
              )->a( n = `xmlns:mvc`      v = `sap.ui.core.mvc`
              )->a( n = `xmlns:template` v = `http://schemas.sap.com/sapui5/extension/sap.ui.core.template/1`

              )->ele( `Page`
                  )->a( n = `title` v = `XML Templating`

                  )->ele( `Table`
                      )->a( n = `items` v = client->_bind( mt_data )

                      )->ele( `columns`
                          )->ele( n = `repeat` ns = `template`
                              )->a( n = `list` v = `{template>/MT_LAYOUT}`
                              )->a( n = `var`  v = `L0`

                              )->ele( `Column`
                                  )->a( n = `mergeDuplicates` v = `{L0>MERGE}`
                                  )->a( n = `visible`         v = `{L0>VISIBLE}`

                                  )->tag( `Text`
                                      )->a( n = `text` v = `{L0>FNAME}`

                              )->end(

                          )->end(

                      )->end(

                      )->ele( `items`
                          )->ele( `ColumnListItem`
                              )->ele( `cells`
                                  )->ele( n = `repeat` ns = `template`
                                      )->a( n = `list` v = `{template>/MT_LAYOUT}`
                                      )->a( n = `var`  v = `L1`

                                      )->tag( `ObjectIdentifier`
                                          )->a( n = `text` v = `{= '{' + ${L1>FNAME} + '}' }` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

Set a row's `visible` to `false` and re-run: the column still exists, but is
hidden. Delete the row from `mt_layout`, and neither the column nor its cells
are created.

## `template:if` / `template:then` / `template:else` — Conditionals

`template:if` evaluates an expression against the templating model and keeps or drops its children. A `template:then` / `template:else` pair makes a two-branch switch:

```abap
client->_bind( mv_flag ).

view->ele( n = `if` ns = `template`
    )->a( n = `test` v = `{template>/MV_FLAG}`

    )->ele( n = `then` ns = `template`
        )->tag( n = `Icon` ns = `core`
            )->a( n = `src`   v = `sap-icon://accept`
            )->a( n = `color` v = `green`
    )->end(

    )->ele( n = `else` ns = `template`
        )->tag( n = `Icon` ns = `core`
            )->a( n = `src`   v = `sap-icon://decline`
            )->a( n = `color` v = `red` ).
```

`view` is a container of a view that also declares `xmlns:core`. The test argument follows the UI5 rules: any binding expression works, and the string `"false"` is treated as boolean `false`. For richer conditions use expression binding, e.g. `` `{= ${template>/MV_COUNT} > 0 }` ``.

`template:elseif` needs nothing extra: it is the same `ele` call with a different name, `ns = template` and a `test` attribute, placed between the `then` and the `else`. The form in the next section picks one of four controls with it.

## Meta Model: a Form from a Field Catalog

The table above is driven by a flat list. A form usually needs more: fields in groups, and a control that depends on the type of the field. That is a meta model in the sense of UI5's OData meta model — a description of the entity — and in abap2UI5 it is a deep ABAP structure:

```abap
TYPES:
  BEGIN OF ty_s_field,
    name  TYPE string,
    label TYPE string,
    type  TYPE string,
  END OF ty_s_field,
  ty_t_field TYPE STANDARD TABLE OF ty_s_field WITH EMPTY KEY.

TYPES:
  BEGIN OF ty_s_group,
    title   TYPE string,
    t_field TYPE ty_t_field,
  END OF ty_s_group,
  ty_t_group TYPE STANDARD TABLE OF ty_s_group WITH EMPTY KEY.

TYPES:
  BEGIN OF ty_s_meta,
    entity  TYPE string,
    t_group TYPE ty_t_group,
  END OF ty_s_meta.

ms_meta = VALUE #(
  entity  = `Person`
  t_group = VALUE #(
    ( title   = `General`
      t_field = VALUE #( ( name = `NAME` label = `Name`       type = `STRING` )
                         ( name = `DATE` label = `Birth Date` type = `DATE` )
                         ( name = `CITY` label = `City`       type = `STRING` ) ) )
    ( title   = `Details`
      t_field = VALUE #( ( name = `AGE`    label = `Age`    type = `NUMBER` )
                         ( name = `ACTIVE` label = `Active` type = `BOOLEAN` ) ) ) ) ).
```

Four instructions turn it into a form:

- **`template:with`** gives the meta model a short name: `path = template>/MS_META`, `var = meta`, and everything inside reads `{meta>...}`. The `path` attribute is a plain path, without braces.
- **Nested `template:repeat`** — the outer loop runs over the groups and writes a `core:Title` per group. The inner one runs over `{group>T_FIELD}`, a path relative to the outer loop's variable. It writes a `Label` and a control per field.
- **`template:if` / `template:elseif` / `template:else`** picks that control from the field's type.
- **`startIndex` / `length`** in the binding info of a `list` cut the loop — the header shows the first two fields of the first group only.

The values the controls show are ordinary runtime bindings. The container carries an element binding to the record (`binding = {/MS_DETAIL}`), and each control's value is composed at templating time from the field name, the same expression-binding trick as the table cells above. `ms_detail` is a structure with one component per field name of the meta model, and the view also declares `xmlns:core`, `xmlns:form` (`sap.ui.layout.form`) and `xmlns:template`:

```abap
client->_bind( ms_meta ).
client->_bind( ms_detail ).

DATA(box) = view->ele( n = `with` ns = `template`
    )->a( n = `path` v = `template>/MS_META`
    )->a( n = `var`  v = `meta`
    )->ele( `VBox`
        )->a( n = `binding` v = `{/MS_DETAIL}` ).

box->ele( `ObjectHeader`
    )->a( n = `title` v = `{meta>ENTITY}`
    )->ele( `attributes`
        )->ele( n = `repeat` ns = `template`
            )->a( n = `list` v = `{path: 'meta>T_GROUP/0/T_FIELD', startIndex: 0, length: 2}`
            )->a( n = `var`  v = `head`
            )->tag( `ObjectAttribute`
                )->a( n = `title` v = `{head>LABEL}`
                )->a( n = `text`  v = `{= '{' + ${head>NAME} + '}' }` ).

DATA(field) = box->ele( n = `SimpleForm` ns = `form`
    )->a( n = `editable` b = abap_true
    )->a( n = `layout`   v = `ResponsiveGridLayout`
    )->ele( n = `content` ns = `form`
        )->ele( n = `repeat` ns = `template`
            )->a( n = `list` v = `{meta>T_GROUP}`
            )->a( n = `var`  v = `group`
            )->tag( n = `Title` ns = `core`
                )->a( n = `text` v = `{group>TITLE}`
            )->ele( n = `repeat` ns = `template`
                )->a( n = `list` v = `{group>T_FIELD}`
                )->a( n = `var`  v = `field` ).

field->tag( `Label`
    )->a( n = `text` v = `{field>LABEL}` ).

field->ele( n = `if` ns = `template`
    )->a( n = `test` v = `{= ${field>TYPE} === 'BOOLEAN' }`
    )->ele( n = `then` ns = `template`
        )->tag( `Switch`
            )->a( n = `state` v = `{= '{' + ${field>NAME} + '}' }`
    )->end(
    )->ele( n = `elseif` ns = `template`
        )->a( n = `test` v = `{= ${field>TYPE} === 'DATE' }`
        )->tag( `DatePicker`
            )->a( n = `value`       v = `{= '{' + ${field>NAME} + '}' }`
            )->a( n = `valueFormat` v = `yyyy-MM-dd`
    )->end(
    )->ele( n = `elseif` ns = `template`
        )->a( n = `test` v = `{= ${field>TYPE} === 'NUMBER' }`
        )->tag( `StepInput`
            )->a( n = `value` v = `{= '{' + ${field>NAME} + '}' }`
    )->end(
    )->ele( n = `else` ns = `template`
        )->tag( `Input`
            )->a( n = `value` v = `{= '{' + ${field>NAME} + '}' }` ).
```

Move a field to the other group, reorder it or change its type, and the form follows — no view code changes. In the sample the paths are composed from `client->_bind_path( ms_meta )` rather than written as literals; the literals above only keep the snippet short.

The full sample is `Z2UI5_CL_SMP_APP_173`.

::: warning Only the `template>` model
The frontend hands the preprocessor exactly one model: the view's JSON model, as `template`. A UI5 OData meta model — `{meta>/...}` against the `$metadata` of a service, `sap.ui.model.odata.AnnotationHelper` — is not available at templating time, not even with an OData default model from `switch_default_model_path`. Read the metadata in ABAP and bind the result, as above.
:::

## Re-rendering

Templating runs once, so a change in the templating model takes effect only when the view is rebuilt. After the user toggles a flag, render the view again:

```abap
IF client->check_on_event( `CHANGE_FLAG` ).
  view_display( ).   " builds and ships the view again
ENDIF.
```

`Z2UI5_CL_SMP_APP_173` does this to swap an icon through `template:if`.

**A templated nested view** keeps the templated part separate from the main view, as in `Z2UI5_CL_SMP_APP_176`:

```abap
" Main view: holds the container for the nested view
DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
    )->ele( n = `View` ns = `mvc`
        )->a( n = `xmlns`     v = `sap.m`
        )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

        )->ele( `Shell`
            )->ele( `Page`
                )->a( n = `title` v = `Main View`
                )->tag( `VBox`
                    )->a( n = `id` v = `box_nest` ).   " ...

client->view_display( view->stringify( ) ).

" Nested templated view: inserted into the main view by id.
" The template namespace has to be declared on the nested view's root.
client->_bind( mt_layout ).

DATA(nested) = z2ui5_cl_ui5_view_builder=>factory(
    )->ele( n = `View` ns = `mvc`
        )->a( n = `xmlns`          v = `sap.m`
        )->a( n = `xmlns:mvc`      v = `sap.ui.core.mvc`
        )->a( n = `xmlns:template` v = `http://schemas.sap.com/sapui5/extension/sap.ui.core.template/1`

        )->ele( `Panel`
            )->a( n = `headerText` v = `Nested View`

            )->ele( `Table`
                )->a( n = `items` v = client->_bind( mt_data )

                )->ele( `columns`
                    )->ele( n = `repeat` ns = `template`
                        )->a( n = `list` v = `{template>/MT_LAYOUT}`
                        )->a( n = `var`  v = `L0`

                        )->ele( `Column` ).   " ...

client->nest_view_display( val            = nested->stringify( )
                           id             = `box_nest`
                           method_insert  = `addItem`
                           method_destroy = `removeAllItems` ).
```

Give the nested view a container of its own (`box_nest`), because `method_destroy` empties it completely; see [Nested Views](/cookbook/view/nested_views#the-basic-pattern).

::: warning A nested template reads the data of the previous response
The frontend builds a nested view before it takes over the new data of the same response. If the handler changes `mt_layout` and calls only `nest_view_display`, the change shows up one call later. Display the main view as well: it brings the new data, and the nested view is built after it.
:::

```abap
ELSEIF client->check_on_event( `TOGGLE_AGE` ).
  ASSIGN mt_layout[ fname = `AGE` ] TO FIELD-SYMBOL(<age>).
  <age>-visible = COND #( WHEN <age>-visible = `true` THEN `false` ELSE `true` ).
  main_display( ).     " the app's own methods around the two
  nested_display( ).   " display calls above
```

If the main view has to stay on screen, build the nested columns with an ABAP `LOOP` instead of `template:repeat`.

## Templating vs ABAP-side Composition

Pick by what the dynamic part is:

| Situation                                                            | Approach                                                                             |
| -------------------------------------------------------------------- | ------------------------------------------------------------------------------------ |
| A control per condition or per row, decided once per render          | ABAP `IF` or `LOOP` around the builder calls — no `template:` namespace involved     |
| Reusable XML fragment that UI5 itself should expand against metadata | `template:repeat` / `template:if` — keeps the templating logic in the view layer     |
| Cells of a table where the column set itself is data-driven          | `template:repeat` — UI5 expands columns and cell bindings in one pass, as in app 173 |
| A form or table described by a meta model (groups, fields, types)    | `template:with` + nested `template:repeat` + `template:if`/`elseif`, as in app 173   |

Plain ABAP control flow covers most cases and is easier to debug. Use `template:` when the expansion should live in the view (closer to standard UI5 patterns) or when a metadata-style structure is mapped onto controls.

## Tips

- Inside `template:repeat`, prefer `{var>FIELD}` over deeper paths — it keeps the body readable and lets you nest repeats with distinct `var` names (`L0`, `L1`, ...) without collisions.
- Use expression binding (`{= ... }`) when the value is itself a binding string: templating-time expressions can read `${var>...}` and concatenate strings, which is how dynamic cell bindings are assembled.
- If a templated control does not update after a data change, the view was not rebuilt — call `view_display` again.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Metadata-Driven Table and Form | [`Z2UI5_CL_SMP_APP_173`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_173.clas.abap) |
| Dynamic Content in a Nested View | [`Z2UI5_CL_SMP_APP_176`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_176.clas.abap) |

<!-- samples:end -->
