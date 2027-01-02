---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_493
  - z2ui5_cl_smp_app_050
  - z2ui5_cl_smp_app_255
description: How an abap2UI5 view is defined - a standard UI5 XML view sent from ABAP, built with the view builder control by control, and where to look for controls.
---
# Building a View

abap2UI5 uses [SAP UI5](https://sapui5.hana.ondemand.com) on the frontend
without modification. The ABAP code sends a **standard UI5 XML view**, the
same XML as in a UI5 freestyle project.

So **everything in the UI5 SDK works 1:1 when you write the XML directly**:
any control, property or namespace from the
[UI5 Demo Kit](https://sapui5.hana.ondemand.com/sdk). XML copied from there
renders as it is.

## Sending a View

![The main view fills the screen; a nested view is a part of it, a popup lies on top of it, a popover sits beside one control](/cookbook/view/view-slots.svg)

`view_display( )` fills the first of these four places;
[nested views](/cookbook/view/nested_views),
[popups](/cookbook/popup_popover/popup) and
[popovers](/cookbook/popup_popover/popover) have a page each.

The simplest case sends an XML string:

```abap
CLASS zcl_sample_view_xml DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_view_xml IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      client->view_display(
          |<mvc:View xmlns="sap.m" xmlns:mvc="sap.ui.core.mvc" | &
          |          displayBlock="true" height="100%">| &
          |  <Shell>| &
          |     <Page title="My title">| &
          |         <Text text="My text"/>| &
          |     </Page>| &
          |  </Shell>| &
          |</mvc:View>| ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

`<Text>` can be any other control from the SDK.

### Page Transitions

By default a new main view replaces the old one at once. `view_display( )`
takes a `transition`, one of the names `sap.m.NavContainer` knows, and the
old view then stays on screen until the new one is built and leaves with the
animation:

```abap
client->view_display( val        = view->stringify( )
                      transition = client->cs_transition-slide ).
```

| `cs_transition` | What plays |
|---|---|
| `slide` | the new page comes in from the right |
| `base_slide` | the classic full-width slide; a UI5 release before 1.74 plays `slide` |
| `fade` | the pages cross-fade |
| `flip` | the page turns over |
| `show` | no animation, but the old page stays up until the new one is built |

Pass it where the *screen* changes, in the `check_on_navigated( )` branch, and
not on every re-render. The way back needs nothing: after `nav_app_leave( )`
or a browser Back under hash routing, the page being left runs the transition
it arrived with in reverse. An app that steps back between its own screens,
the Previous button of a wizard, says so with `transition_back = abap_true`.

## The View Builder

`z2ui5_cl_ui5_view_builder` produces the same XML by method chaining: one call
per control, so the shape of the chain is the shape of the view.
`stringify( )` renders the tree into the XML string:

```abap
CLASS zcl_sample_view_builder DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_view_builder IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->a( n = `title` v = `My title`

                      )->tag( `Text`
                          )->a( n = `text` v = `My text` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

Both classes produce the same view. Raw strings are fine for a handful of
lines, the builder scales better for real apps. Either way the view is built
in the `check_on_navigated( )` branch and nowhere else; the reason is on
[App Structure](/cookbook/event_navigation/life_cycle).

Four verbs, and no catalog of controls behind them:

| | |
| --- | --- |
| `ele( )` | add a control and **descend** into it — for a container |
| `tag( )` | add a control and **stay** — for a leaf |
| `a( )` | set **one** attribute on the control the chain is pointing at |
| `end( )` | ascend to the parent |

One rule: `a( )` applies to the control the chain is **pointing at**, the
child just added by `ele( )` or `tag( )`. So an attribute follows its own
control, and a control receives its attributes *before* its first child.
`ele( )` descends and is closed by an `end( )`; `tag( )` stays, so a run of
leaves needs no `end( )`. **The trailing `end( )`s are optional**:
`stringify( )` always renders from the root, wherever the chain stopped, so
the examples on this site end on their last attribute.

The root `mvc:View` and its `xmlns` declarations are written by hand, as in
any UI5 view; the builder does not add them.

The builder knows no control names, so **it can express every control,
property and aggregation UI5 has**, including those of later releases. Name
and namespace are written into the XML verbatim, in the SDK's camelCase. An
aggregation is an element like any other and carries its parent's
namespace — `<m:content>` under a Page is
``ele( n = `content` ns = `m` )``, a default-namespace `<columns>` inside an
`sap.ui.table.Table` is ``ele( `columns` )``.

### The Three Forms of an Attribute

`a( )` takes the attribute's name and exactly **one** of three value
parameters — never two, never none:

| Parameter | Takes | Written into the XML as | Use it for |
|---|---|---|---|
| `v` | any string | as it is | a binding (`client->_bind( )`), an event (`client->_event( )`), a `{/path}` or `{= …}` template, an expression — and constant text, which needs no escaping |
| `b` | an ABAP boolean | `true` / `false` | a flag: `editable`, `visible`, `enabled`. A bare `v = flag` does not compile (`v` is a string) and `v = xsdbool( … )` renders `X`, which UI5 does not read as true |
| `t` | any string | escaped as a **literal** | text that comes from data — a name read from a table, a user's input. UI5 reads a brace in an attribute value as a binding, so through `v` a value such as `{A}` is resolved as a binding path (and can read arbitrary paths out of the model) instead of shown |

```abap
    )->a( n = `editable` b = mv_edit_mode
    )->a( n = `visible`  b = xsdbool( lines( mt_item ) > 0 )
    )->a( n = `title`    t = |Edit { ms_order-customer }| )
```

`t` is `z2ui5_cl_ui5_view_builder=>escape_literal( )` applied to the whole
value. Call that method directly only when **one** attribute mixes literal
text with a binding, so the escaping has to be applied to a part:

```abap
    )->a( n = `title` v = |{ z2ui5_cl_ui5_view_builder=>escape_literal( mv_search ) }: \{/COUNT\} hits| )
```

XML escaping is separate and always applied on render, for all three.

### Ids

An `id` is an attribute like any other: ``)->a( n = `id` v = `tab` )``.
The backend addresses a control by its id in a control call
(`cs_event-control_by_id`), a `binding_call`, a popover's `by_id`, the anchor
of a nested view, and in `set_focus`, `scroll_to` and `scroll_into_view`.

UI5 prefixes the id with the view's own id when the view is built, so the DOM
and an event parameter carry `mainView--tab`. That is why
`${$parameters>/id}` on
[Handling Events in ABAP](/cookbook/event_navigation/backend#parameters) comes
back with the `--` in front. The backend side never writes the prefix: the
frontend finds the plain id inside the right view.

An aggregation is a list of child controls, such as the `items` of a table;
its template is the one row UI5 copies for every entry. A control cloned from
a template has no id the backend can spell. Use the
`<id>/<aggregation>/<index>` form of a control call; see
[Frontend Actions](/cookbook/event_navigation/frontend#calling-control-methods-on-the-frontend).

Tips for working with views:
- The [VS Code extension](/advanced/vscode) gives
  the chain completion and hover for the whole UI5 API, and checks the view
  while you type.
- The [abap2UI5 linter](/advanced/linter) rebuilds the view
  from your chain and reports unknown controls, properties, enum values and
  `@since` violations — no SAP system involved.
- See the [sample catalog](https://abap2ui5.github.io/samples-site/) for ready-made
  examples to copy and adapt.

::: warning Respect the UI5 Control Aggregation Rules
The builder nests **any** control inside **any** other; UI5 does not. Every
UI5 control defines aggregations (e.g. `sap.m.Page` has `content`,
`headerContent`, `footer`), and each aggregation accepts only certain child
control types (often an interface or base class).

A violation can break the screen: controls are missing or misplaced, the
browser console shows runtime errors, or a bug appears only on certain
devices or themes.

**Check the [UI5 SDK](https://sapui5.hana.ondemand.com) for each control**:
- which aggregations it exposes,
- which child types those aggregations accept,
- which parent controls are valid for it.

The ABAP compiler cannot catch these mistakes. The
[abap2UI5 linter](/advanced/linter) catches a large part of them before you
deploy; the rest has to be verified against the SDK.
:::

## Where to Look for Controls

**The UI5 documentation is the reference** for anything visual:

- [UI5 Demo Kit](https://sapui5.hana.ondemand.com/sdk) — interactive samples for every control
- [UI5 Control API](https://sapui5.hana.ondemand.com/sdk/#/api) — properties, aggregations, events

Copy a control's XML from there into `view_display( )`. abap2UI5 has no
control catalog of its own.

A copied control may be deprecated. The XML is passed through 1:1, so a
deprecated control renders like any other until UI5 removes it, as it removed
the Belize themes in 1.136. The framework does not check this; the
[linter](/advanced/linter) reports a deprecated control, member or whole
library against the release *your* system runs. The current list is
[ui5.sap.com/#/api/deprecated](https://ui5.sap.com/#/api/deprecated).

One trap is the *namespace* of a control that exists twice. `Avatar` with no
`ns` resolves through the view's default `xmlns` to `sap.m.Avatar`, the one to
use; ``ns = `f` `` produces `<f:Avatar>` — `sap.f.Avatar`, deprecated since
1.73. Both `sap.m.Avatar` and the deprecation arrived in 1.73, so on 1.71 and
1.72 `sap.f.Avatar` is the only one there is. `AvatarGroup` and
`AvatarGroupItem` (1.73 too) are the other way round: they live in `sap.f` and
need the prefix. The same happens with whole libraries: half of the controls
of `sap.ui.commons` (`Button`, `Label`, `Dialog`, `Panel`, …) exist under the
same name in `sap.m`, so XML copied from an old tutorial can bring along a
library that has been dead since 1.38 and still render something.

## Choosing a Control

The choices that come up in almost every abap2UI5 app:

| Need                              | Use                                                   | Notes                                                                              |
| --------------------------------- | ----------------------------------------------------- | ---------------------------------------------------------------------------------- |
| Tabular data, columns, sorting    | `sap.m.Table`                                         | Responsive, supports growing/p13n. Default choice for business data.               |
| Flat list with icons/avatars      | `sap.m.List` with `StandardListItem`                  | Lighter than `Table` when columns are not needed.                                  |
| Hierarchical data (parent/child)  | `sap.m.Tree` or `sap.ui.table.TreeTable`              | `Tree` is responsive; `TreeTable` shows fixed columns.                             |
| Form with labels + inputs         | `sap.ui.layout.form.SimpleForm`                       | Use this 90% of the time — auto-layouts labels and fields responsively.            |
| Form with custom grid layout      | `sap.ui.layout.form.Form`                             | When `SimpleForm` is not flexible enough.                                          |
| App page with title and content   | `sap.m.Page`                                          | The standard container. Wrap in `sap.m.Shell` for the SAP frame.                   |
| Page with collapsible header      | `sap.f.DynamicPage`                                   | For object pages and analytics screens.                                            |
| Page with action toolbar          | `sap.f.semantic.SemanticPage`                         | Adds semantic actions (edit, delete, share) in the footer.                         |
| Vertical / horizontal stack       | `sap.m.VBox` / `sap.m.HBox`                           | Quick layout without a form.                                                       |
| Tabs                              | `sap.m.IconTabBar`                                    | Use `IconTabFilter` for each tab.                                                  |
| Single-select dropdown            | `sap.m.Select` (≤ 20 items) / `sap.m.ComboBox`        | `ComboBox` allows typing and filtering.                                            |
| Multi-select dropdown             | `sap.m.MultiComboBox`                                 | Pills appear inside the field.                                                     |
| Date / time input                 | `sap.m.DatePicker` / `sap.m.TimePicker` / `sap.m.DateTimePicker` | Needs a formatter — see [Binding → Data-Type Mapping](/cookbook/model/binding#data-type-mapping). |
| Status indicator                  | `sap.m.ObjectStatus`                                  | Colored text + icon for state.                                                     |
| Modal dialog                      | `sap.m.Dialog` (inside a `core:FragmentDefinition`)           | See [Popup](/cookbook/popup_popover/popup).                                        |

When two controls fit, prefer the simpler one: `Table` over `TreeTable`,
`SimpleForm` over `Form`, `Select` over `ComboBox`.

## Next Steps
This produces a static view. [Binding](/cookbook/model/binding) walks through
sharing data between the view and the app logic.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Basics I — Hello World, the Smallest App | [`Z2UI5_CL_SMP_APP_493`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_493.clas.abap) |
| Ship Your Own CSS with the View | [`Z2UI5_CL_SMP_APP_050`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_050.clas.abap) |
| FlexBox Layouts with Custom Classes | [`Z2UI5_CL_SMP_APP_255`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_255.clas.abap) |

<!-- samples:end -->
