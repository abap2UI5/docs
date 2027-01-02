---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_173
  - z2ui5_cl_smp_app_176
description: XML templating in abap2UI5 - UI5's template:repeat, template:if and template:with driven from bound ABAP data, a form generated from a meta model, and when to re-render.
---
# XML Templating

XML Templating lets UI5 build a part of the view from data: one column per row
of a field catalog, one input per field of a meta model. Most apps do not need
it. Check here first:

| What you want | What to use |
| --- | --- |
| a control that exists only under a condition | an ABAP `IF` around the builder call |
| one control per row of an internal table | an ABAP `LOOP` that calls the builder for each row |
| a value shown or hidden while the app runs | a bound `visible` property, see [Binding](/cookbook/model/binding) |
| rows of a table | a normal table binding, see [Tables](/cookbook/model/tables) |
| the columns of a table, or the fields of a form, taken from data **and expanded by UI5 in the view** | XML Templating, this page |

The first four rows are easier to write and to debug. For templating, start with
the complete app in [The Whole Thing, Runnable](#the-whole-thing-runnable).

XML Templating is a **UI5 preprocessor feature**. UI5 expands the instructions of the `template` XML namespace — `template:repeat`, `template:if`, `template:then`, `template:elseif`, `template:else`, `template:with` — into plain XML *before* it creates the controls.

The input is a *meta model*: data about the view (which columns a table has, which fields of which type a form shows), not the data the controls display. A UI5 app uses the OData meta model of its service; in abap2UI5 the meta model is plain ABAP data, bound like any other attribute (see [Meta Model](#meta-model-a-form-from-a-field-catalog)).

UI5 references:
[XML Templating](https://ui5.sap.com/#/topic/5ee619fc1370463ea674ee04b65ed83b),
[`template:repeat`](https://ui5.sap.com/#/topic/512e545ba66f4214ba0de1eb56f319e1),
[`template:if`](https://ui5.sap.com/#/topic/fc185952184c48618ef46306a1517f8c).

## How It Works

Templating happens **once**, when the view is created. UI5 replaces each `template:` instruction with the resulting XML, builds the controls from it, and normal data binding takes over. A later change of the data that drives the template changes nothing on the screen until the view is rebuilt, see [Re-rendering](#re-rendering).

Inside a template, the prefix `template>` reads every variable bound with `client->_bind( ... )`:

| ABAP binding                       | Path inside templates       |
| ---------------------------------- | --------------------------- |
| `client->_bind( mt_layout )`       | `{template>/MT_LAYOUT}`     |
| `client->_bind( mv_flag )`    | `{template>/MV_FLAG}`    |

**A variable that is not bound is not in the model.** A `template:repeat` over it produces no controls, and no error appears. So call `client->_bind( )` for every variable a template reads, even where the result is not needed.

`template>` works at templating time only. A binding without it, like `{/MT_DATA}`, is resolved at runtime.

Templating runs in the main view and in nested views, not in a popup or a popover: `template:` instructions are not expanded there.

## `template:repeat` — Loops

`template:repeat` clones its children once per row of the bound list. `view` is a container of the view under construction:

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

- `list` is the path of the table to loop over; `var` is the alias of the row inside the loop (here `L0` for the column headers, `L1` for the cells).
- `template` is an element namespace like any other. Declare it once on the view's root: ``xmlns:template = `http://schemas.sap.com/sapui5/extension/sap.ui.core.template/1` ``.
- `{L0>FNAME}` is read at templating time: the expanded XML contains the text `NAME`, `DATE` or `AGE`.
- `{= '{' + ${L1>FNAME} + '}' }` is an [expression binding](https://ui5.sap.com/#/topic/daf6852a04b44d118963968a1239d2c0) that **builds another binding at templating time**. With the field name `NAME` it expands to `text="{NAME}"`, a normal runtime binding against the row of `mt_data`.
- `list` also takes a binding info: `{path: '...', startIndex: 0, length: 2}` loops over a slice of the table, see [Meta Model](#meta-model-a-form-from-a-field-catalog) below.

## The Whole Thing, Runnable

The snippet above as an app. One loop builds the three columns, the other the
cells, each bound to its field:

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

With `visible = false` in a row of `mt_layout`, the column exists but is hidden.
Without the row, neither the column nor its cells are created.

## `template:if` / `template:then` / `template:else` — Conditionals

`template:if` keeps or drops its children depending on `test`. A `template:then` / `template:else` pair makes two branches:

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

The view also declares `xmlns:core`. `test` takes any binding expression, e.g. `` `{= ${template>/MV_COUNT} > 0 }` ``; the string `"false"` counts as `false`.

`template:elseif` takes a `test` of its own and goes between the `then` and the `else`. The form in the next section picks one of four controls with it.

## Meta Model: a Form from a Field Catalog

A form usually needs more than a flat list: fields in groups, and a control that depends on the type of the field. Describe it in a deep ABAP structure:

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

- **`template:with`** gives the meta model a short name: with `var = meta`, everything inside reads `{meta>...}`. Its `path` is a plain path, without braces.
- **Nested `template:repeat`** — the outer loop writes a `core:Title` per group. The inner one runs over `{group>T_FIELD}`, a path relative to the outer loop's variable, and writes a `Label` and a control per field.
- **`template:if` / `template:elseif` / `template:else`** picks that control from the field's type.
- **`startIndex` / `length`** in the binding info of a `list` cut the loop: the header shows only the first two fields of the first group.

The values are ordinary runtime bindings. The container is bound to the record (`binding = {/MS_DETAIL}`), and each control's binding is built from the field name, as in the table cells above. `ms_detail` is a structure with one component per field name of the meta model. The view also declares `xmlns:core`, `xmlns:form` (`sap.ui.layout.form`) and `xmlns:template`:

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

Move a field to the other group, reorder it or change its type, and the form follows without a change in the view code.

The full sample is `Z2UI5_CL_SMP_APP_173`. It composes the paths from `client->_bind_path( ms_meta )` instead of writing them as literals.

::: warning Only the `template>` model
The model with the bound ABAP data is the only one available at templating time. An OData meta model — `{meta>/...}` against the `$metadata` of a service, `sap.ui.model.odata.AnnotationHelper` — is not, not even with an OData default model from `switch_default_model_path`. Read the metadata in ABAP and bind the result, as above.
:::

## Re-rendering

To show a change of the data that drives a template, display the view again:

```abap
IF client->check_on_event( `CHANGE_FLAG` ).
  view_display( ).   " the app's own method: builds and sends the view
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

The nested view has a container of its own (`box_nest`), because `method_destroy` empties it; see [Nested Views](/cookbook/view/nested_views#the-basic-pattern).

::: warning A nested template reads the data of the previous response
The frontend builds a nested view before it takes over the new data of the same response. If the handler changes `mt_layout` and calls only `nest_view_display`, the change shows up one call later. Display the main view as well: it brings the new data, and the frontend always builds it first.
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

| Situation                                                            | Approach                                                                             |
| -------------------------------------------------------------------- | ------------------------------------------------------------------------------------ |
| A control per condition or per row, decided once per render          | ABAP `IF` or `LOOP` around the builder calls                                         |
| A table whose set of columns comes from data                         | `template:repeat` for the columns and the cells                                      |
| A form or table described by a meta model (groups, fields, types)    | `template:with`, nested `template:repeat` and `template:if` / `elseif`               |

An ABAP `LOOP` can build the last two as well and is easier to debug. Use `template:` to keep the expansion in the view, as in a standard UI5 app.

## Tips

- Give nested repeats distinct `var` names (`L0`, `L1`, ...) and read fields as `{var>FIELD}`.
- If a templated control does not change after a data change, the view was not rebuilt: call `view_display` again.
- A field name with a namespace (`/CWM/XCWMAT`) is an absolute path in UI5, so the cell stays empty. Put the result of `z2ui5_cl_ui5_view_builder=>component_path( )` into the meta model instead, see [Binding](/cookbook/model/binding).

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
