---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_493
  - z2ui5_cl_smp_app_050
  - z2ui5_cl_smp_app_255
description: How an abap2UI5 view is defined - a standard UI5 XML view sent from ABAP, built with the view builder control by control, and where to look for controls.
---
# Building a View

An abap2UI5 view is a **standard UI5 XML view** that ABAP sends to the browser,
the same XML as in a UI5 freestyle project. Write it as a string or with the
view builder.

abap2UI5 runs [SAP UI5](https://ui5.sap.com/) without modification. Every
control, property and namespace of the [UI5 Demo Kit](https://ui5.sap.com/)
that your UI5 release has works 1:1, and XML copied from there renders as it is.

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

By default a new main view replaces the old one without an animation. Pass a
`transition` to animate the change. Either way the old view stays on screen
until the new one is built:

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
| `show` | no animation |

Pass it where the *screen* changes, in the `check_on_navigated( )` branch, not
on every re-render. The way back:

- **After `nav_app_leave( )`, or a browser Back under hash routing:** nothing to
  pass. The page being left plays the transition it arrived with, in reverse.
- **Back between an app's own screens,** such as the Previous button of a
  wizard: pass `transition_back = abap_true`.

## The View Builder

`z2ui5_cl_ui5_view_builder` produces the same XML by method chaining.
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

Both classes produce the same screen. Use a raw string for a handful of lines
and the builder for anything larger. Build the view in the
`check_on_navigated( )` branch, not on every roundtrip; the reason is on
[App Structure](/cookbook/event_navigation/life_cycle).

The builder has four methods for the chain:

| | |
| --- | --- |
| `ele( )` | add a control and **descend** into it — for a container |
| `tag( )` | add a control and **stay** — for a leaf |
| `a( )` | set **one** attribute on the control the chain is pointing at |
| `end( )` | ascend to the parent |

`a( )` applies to the control the chain is **pointing at**: the child just added
by `ele( )` or `tag( )`. So give a control its attributes *before* its first
child.

**The trailing `end( )`s are optional**: `stringify( )` always renders from the
root, wherever the chain stopped. The examples on this site end on their last
attribute.

To split a long view, keep a container in a variable and start as many chains
from it as you need, also in a `LOOP` or in a method that takes it as
`TYPE REF TO z2ui5_cl_ui5_view_builder`:

```abap
DATA(tabs) = page->ele( `IconTabBar`
    )->ele( `items` ).

add_tab( items = tabs key = `running` ).
add_tab( items = tabs key = `failed` ).
```

Write the root `mvc:View` and its `xmlns` declarations by hand, as in any UI5
view; the builder does not add them.

The builder knows no control names, so **it can express every control, property
and aggregation UI5 has**. Name and namespace are written into the XML verbatim,
in the SDK's camelCase. An aggregation is an element like any other and carries
its parent's namespace:

- `<m:content>` under a Page: ``ele( n = `content` ns = `m` )``
- a default-namespace `<columns>` inside an `sap.ui.table.Table`:
  ``ele( `columns` )``

A wrong chain raises `VIEW_BUILDER_ERROR` with the reason: an `end( )` past the
root, an `a( )` before the first element, a name that is not a valid XML name.

### The Three Forms of an Attribute

`a( )` takes the attribute's name and exactly **one** of three value
parameters. Two or none raise `VIEW_BUILDER_ERROR`, and so does a second
attribute of the same name on one control:

| Parameter | Takes | Written into the XML as | Use it for |
|---|---|---|---|
| `v` | any string | as it is | a binding (`client->_bind( )`), an event (`client->_event( )`), a `{/path}` or `{= …}` template, an expression — and constant text, which needs no escaping |
| `b` | an ABAP boolean | `true` / `false` | a flag: `editable`, `visible`, `enabled`. A bare `v = flag` does not compile (`v` is a string) and `v = xsdbool( … )` renders `X`, which UI5 does not read as true |
| `t` | any string | escaped as a **literal** | text that comes from data — a name read from a table, a user's input. Through `v`, UI5 reads a value such as `{A}` as a binding path: it is not shown, and it can read any path of the model |

```abap
    )->a( n = `editable` b = mv_edit_mode
    )->a( n = `visible`  b = xsdbool( lines( mt_item ) > 0 )
    )->a( n = `title`    t = |Edit { ms_order-customer }| )
```

`t` applies `z2ui5_cl_ui5_view_builder=>escape_literal( )` to the whole value.
Call that method directly only when **one** attribute mixes literal text with a
binding:

```abap
    )->a( n = `title` v = |{ z2ui5_cl_ui5_view_builder=>escape_literal( mv_search ) }: \{/COUNT\} hits| )
```

XML escaping is separate and always applied, for all three.

### Ids

An `id` is an attribute like any other: ``)->a( n = `id` v = `tab` )``.
The backend addresses a control by its id in a control call
(`cs_event-control_by_id`), a `binding_call`, a popover's `by_id`, the anchor
of a nested view, and in `set_focus`, `scroll_to` and `scroll_into_view`.
Write the plain id in all of them; the frontend finds it inside the right view.

In the DOM and in an event parameter (`${$parameters>/id}` on
[Handling Events in ABAP](/cookbook/event_navigation/backend#parameters)) the
id carries a prefix, for example `__component0---mainView--tab`. The prefix is
not stable: `mainView` and `mainView2` alternate when the main view is
replaced, and a nested view has a generated id. Compare only the part behind
the last `--`.

A control that UI5 copies from a template, one per entry of a bound table or
list, has no id the backend can spell. Use the
`<id>/<aggregation>/<index>` form of a control call; see
[Frontend Actions](/cookbook/event_navigation/frontend#calling-control-methods-on-the-frontend).

Tips for working with views:
- The [VS Code extension](/advanced/vscode) completes the chain, explains the
  UI5 API on hover and checks the view while you type.
- The [abap2UI5 linter](/advanced/linter) reports unknown controls, properties,
  enum values and `@since` violations in your chain, without an SAP system.
- The [sample catalog](https://abap2ui5.github.io/samples-site/) has examples to
  copy and adapt.

::: warning Respect the UI5 Control Aggregation Rules
The builder nests **any** control inside **any** other; UI5 does not. Every
UI5 control defines aggregations (e.g. `sap.m.Page` has `content`,
`headerContent`, `footer`), and each accepts only certain child control types.
After a violation controls are missing or misplaced, or the browser console
shows errors, sometimes only on certain devices or themes.

Look up in the [UI5 SDK](https://ui5.sap.com/) which aggregations a control has
and which child types they accept. The ABAP compiler cannot catch these
mistakes; the [abap2UI5 linter](/advanced/linter) catches a large part of them
before you deploy.
:::

## Where to Look for Controls

abap2UI5 has no control catalog of its own; the UI5 documentation is the
reference:

- [UI5 Demo Kit](https://ui5.sap.com/) — interactive samples for every control,
  with XML to copy into `view_display( )`
- [UI5 Control API](https://ui5.sap.com/#/api) — properties, aggregations, events

**Deprecated controls.** A deprecated control renders like any other until UI5
removes it, as it removed the Belize themes in 1.136. The framework does not
check this; the [linter](/advanced/linter) reports a deprecated control, member
or library against the release *your* system runs. The current list is
[ui5.sap.com/#/api/deprecated](https://ui5.sap.com/#/api/deprecated).

**Controls that exist twice.** The namespace decides which one you get:

- `Avatar` with no `ns` is `sap.m.Avatar` through the view's default `xmlns`.
  Use that one from 1.73 on. ``ns = `f` `` gives `sap.f.Avatar`, deprecated
  since 1.73 but the only one on 1.71 and 1.72.
- `AvatarGroup` and `AvatarGroupItem` (from 1.73 on) live in `sap.f` and need
  the prefix.
- Many controls of `sap.ui.commons` (`Button`, `Label`, `Dialog`, `Panel`, …)
  exist under the same name in `sap.m`. XML copied from an old tutorial can
  bring that library along, deprecated since 1.38, and still render.

**Plain HTML** works too: declare `xmlns:html` as `http://www.w3.org/1999/xhtml`
and write ``ele( n = `div` ns = `html` )``. An `onclick` on it does not run, the
[Content Security Policy](/configuration/security#default-csp) blocks inline
script. Use a UI5 control with a `press` event, for example a `Link`.

## Choosing a Control

The choices that come up in almost every abap2UI5 app:

| Need                              | Use                                                   | Notes                                                                              |
| --------------------------------- | ----------------------------------------------------- | ---------------------------------------------------------------------------------- |
| Tabular data, columns, sorting    | `sap.m.Table`                                         | Responsive, supports growing/p13n. Default choice for business data.               |
| Flat list with icons/avatars      | `sap.m.List` with `StandardListItem`                  | Lighter than `Table` when columns are not needed.                                  |
| Hierarchical data (parent/child)  | `sap.m.Tree` or `sap.ui.table.TreeTable`              | `Tree` is responsive; `TreeTable` shows fixed columns.                             |
| Form with labels + inputs         | `sap.ui.layout.form.SimpleForm`                       | Default choice: lays out labels and fields responsively.                            |
| Form with custom grid layout      | `sap.ui.layout.form.Form`                             | When `SimpleForm` is not flexible enough.                                          |
| App page with title and content   | `sap.m.Page`                                          | The standard container. `sap.m.Shell` around it limits the width on wide screens.   |
| Page with collapsible header      | `sap.f.DynamicPage`                                   | For object pages and analytics screens.                                            |
| Page with action toolbar          | `sap.f.semantic.SemanticPage`                         | Places semantic actions: edit, delete and share in the title, messages in the footer. |
| Vertical / horizontal stack       | `sap.m.VBox` / `sap.m.HBox`                           | Quick layout without a form.                                                       |
| Tabs                              | `sap.m.IconTabBar`                                    | One `IconTabFilter` per tab, see [Tabs](#tabs).                                    |
| Single-select dropdown            | `sap.m.Select` (≤ 20 items) / `sap.m.ComboBox`        | `ComboBox` allows typing and filtering.                                            |
| Multi-select dropdown             | `sap.m.MultiComboBox`                                 | Pills appear inside the field.                                                     |
| Date / time input                 | `sap.m.DatePicker` / `sap.m.TimePicker` / `sap.m.DateTimePicker` | Needs a formatter — see [Binding → Data-Type Mapping](/cookbook/model/binding#data-type-mapping). |
| Status indicator                  | `sap.m.ObjectStatus`                                  | Colored text + icon for state.                                                     |
| Modal dialog                      | `sap.m.Dialog` (inside a `core:FragmentDefinition`)           | See [Popup](/cookbook/popup_popover/popup).                                        |
| Step-by-step entry                | `sap.m.Wizard` with `WizardStep`                      | `Z2UI5_CL_SMP_APP_202`; the backend picks the next step with `setNextStep`. |
| Panel beside the content          | `sap.ui.layout.DynamicSideContent`                    | Shown and hidden by a bound `showSideContent`: `Z2UI5_CL_SMP_APP_541`. |
| List and detail side by side      | `sap.f.FlexibleColumnLayout`                          | See [Nested Views](/cookbook/view/nested_views#master-detail-with-flexiblecolumnlayout). |
| Several actions behind one button | `sap.m.MenuButton` with `Menu`                        | See [Popover](/cookbook/popup_popover/popover#a-menu-on-a-button). |
| List of messages                  | `sap.m.MessageView`                                   | See [Message](/cookbook/translation_messages/message#more-than-one-message-at-a-time). |
| Chart                             | `sap.viz.ui5.controls.VizFrame`                       | SAPUI5 only, not in OpenUI5: `Z2UI5_CL_SMPC_SAPUI5_012` in samples-controls. |
| KPI tile | `sap.m.GenericTile` with `TileContent` and `NumericContent` | In a `FlexBox` with `wrap` `Wrap`, the tiles break into rows on a phone. |
| Progress bar | `sap.m.ProgressIndicator` | `percentValue` takes an `i`; the text is `displayValue`. |

When two controls fit, prefer the simpler one: `Table` over `TreeTable`,
`SimpleForm` over `Form`, `Select` over `ComboBox`.

### Charts

abap2UI5 uses the chart controls of UI5. The chart library `sap.viz` is part of
SAPUI5, not of OpenUI5: set the
[bootstrap source](/configuration/setup/ui5_bootstrapping) to SAPUI5. The sample
`Z2UI5_CL_SMPC_SAPUI5_012` in samples-controls shows its `VizFrame`.

### Tabs

An `IconTabBar` holds one `IconTabFilter` per tab, with the content of the tab
inside. Switching needs no event. Bind `selectedKey`, and the app knows the open
tab and shows it again after the next `view_display( )`:

```abap
)->ele( `IconTabBar`
    )->a( n = `selectedKey` v = client->_bind( mv_tab )
    )->ele( `items`
        )->ele( `IconTabFilter`
            )->a( n = `key`  v = `general`
            )->a( n = `text` v = `General`
            )->tag( `Text`
                )->a( n = `text` v = `General data`
        )->end(
        )->ele( `IconTabFilter`
            )->a( n = `key`  v = `items`
            )->a( n = `text` v = `Items`
            )->tag( `Text`
                )->a( n = `text` v = `Item data` )
```

To open a tab from ABAP, set `mv_tab` to its key. To load the data of a tab when
it is opened, handle the event `select`. `count` of an `IconTabFilter` shows a
number above its text; bind it to an `i`, and it follows the data.

## Next Steps
[Binding](/cookbook/model/binding) connects the view to the data of the app.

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
