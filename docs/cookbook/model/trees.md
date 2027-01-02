---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_460
  - z2ui5_cl_smp_app_461
  - z2ui5_cl_smp_app_462
  - z2ui5_cl_smp_app_463
description: Trees in abap2UI5 - a nested internal table bound to sap.m.Tree, the child-table field that names the levels, selection, the expand state across roundtrips, lazy loading and the TreeTable.
---
# Trees

A tree shows a nested internal table: each row holds a table of its child rows.
Use `sap.m.Tree` for a list of nodes and `sap.ui.table.TreeTable` for nodes with
several columns.

## Tree
Define one row type per level, each with a table of the next level:
```abap
CLASS zcl_sample_tree DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    TYPES:
      BEGIN OF ty_prodh_node_level3,
        is_selected TYPE abap_bool,
        text        TYPE string,
        prodh       TYPE string,
      END OF ty_prodh_node_level3,
      BEGIN OF ty_prodh_node_level2,
        is_selected TYPE abap_bool,
        text        TYPE string,
        prodh       TYPE string,
        nodes       TYPE STANDARD TABLE OF ty_prodh_node_level3 WITH EMPTY KEY,
      END OF ty_prodh_node_level2,
      BEGIN OF ty_prodh_node_level1,
        is_selected TYPE abap_bool,
        text        TYPE string,
        prodh       TYPE string,
        nodes       TYPE STANDARD TABLE OF ty_prodh_node_level2 WITH EMPTY KEY,
      END OF ty_prodh_node_level1,
      ty_prodh_nodes TYPE STANDARD TABLE OF ty_prodh_node_level1 WITH EMPTY KEY.
    DATA prodh_nodes    TYPE ty_prodh_nodes.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_tree IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      prodh_nodes = VALUE #( (
          text = `Machines`
          prodh  = `00100`
          nodes  = VALUE #( (
              text = `Pumps`
              prodh = `0010000100`
              nodes = VALUE #( (
                  text  = `Pump 001`
                  prodh = `001000010000000100` ) (
                  text  = `Pump 002`
                  prodh = `001000010000000105` ) )
          ) ) ) (
          text  = `Paints`
          prodh = `00110`
          nodes = VALUE #( (
              text  = `Gloss paints`
              prodh = `0011000105`
              nodes = VALUE #( (
                  text  = `Paint 001`
                  prodh = `001100010500000100` ) (
                  text  = `Paint 002`
                  prodh = `001100010500000105` )
      ) ) ) ) ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->ele( `Tree`
                      )->a( n = `items` v = client->_bind( prodh_nodes )
                      )->a( n = `mode`  v = `MultiSelect`

                      )->ele( `items`
                          )->tag( `StandardTreeItem`
                              )->a( n = `selected` v = `{IS_SELECTED}`
                              )->a( n = `title`    v = `{TEXT}` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

- **Child table:** its name (`nodes` above) is free to choose, but must be the
  same on all levels.
- **Selection:** in the mode `MultiSelect`, the user's selection is written into
  `is_selected` through the `selected` property. In the default mode `None` an
  item cannot be selected and `selected` is ignored.
- **Size:** a `sap.m.Tree` shows at most 100 rows, the rows of opened nodes
  included. For a larger tree raise the limit of the view, see
  [More than 100 Rows](/cookbook/model/size_limit).

## The Expand State Across Roundtrips

An event handler that only changes the bound table leaves the opened nodes
open. A `view_display( )` builds a new tree, which starts collapsed. To keep the
opened nodes, give the tree an `id` and put the invisible control `z2ui5:Tree`
next to it, with that id as `tree_id`:

```abap
)->a( n = `xmlns:z2ui5` v = `z2ui5.cc`

...

)->ele( `Tree`
    )->a( n = `id`    v = `tree1`
    )->a( n = `items` v = client->_bind( prodh_nodes )
    )->tag( `StandardTreeItem`
        )->a( n = `title` v = `{TEXT}`
)->end(
)->tag( n = `Tree` ns = `z2ui5`
    )->a( n = `tree_id` v = `tree1` )
```

A tree in the main view and one in a popup keep independent states, also under
the same id.

With or without `z2ui5:Tree`, an open node is remembered by its **position** in
the nested table. When you insert or delete a row above it, another node is open
afterwards.

## Reacting to Expand and Collapse

`toggleOpenState` fires when the user opens or closes a node. Send the path of
the node and its new state:

```abap
)->ele( `Tree`
    )->a( n = `items`           v = client->_bind( prodh_nodes )
    )->a( n = `toggleOpenState` v = client->_event(
                                      val   = `TOGGLE`
                                      t_arg = VALUE #( ( `${$parameters>/itemContext}.getPath()` )
                                                       ( `${$parameters>/expanded}` ) ) )
```

The numbers in the path start at 0: `/PRODH_NODES/1/NODES/0` is
`prodh_nodes[ 2 ]-nodes[ 1 ]`. Do not use the event parameter `itemIndex` to
find the node: it counts the *visible* rows and shifts with every node that is
open above it.

### Loading a Level on Demand

For a large hierarchy, read each level when the user opens it:

1. Send the first level, with **one placeholder row** in the `nodes` table of
   every node that may have children. A node whose `nodes` table is empty
   shows no expand arrow.
2. In the `TOGGLE` branch, when the node was expanded and still holds the
   placeholder, replace its `nodes` with the rows read from the database.
3. Return without a `view_display( )`. The changed table reaches the tree and
   the node stays open.

[`Z2UI5_CL_SMPC_APP_496`](https://github.com/abap2UI5/samples-controls/blob/main/src/01/01/z2ui5_cl_smpc_app_496.clas.abap)
is the complete app. It also splits the path into row numbers.

## `TreeTable`

`sap.ui.table.TreeTable` shows a hierarchy with columns, such as subtotals or a
bill of material. Bind the nested table to `rows`. `arrayNames` names the
component with the children, `numberOfExpandedLevels` says how many levels start
open. Declare `xmlns:table` = `sap.ui.table` on the view:

```abap
)->ele( n = `TreeTable` ns = `table`
    )->a( n = `id`   v = `tree`
    )->a( n = `rows` v = |\{ path: '{ client->_bind_path( t_tree ) }', | &&
                        |parameters: \{ arrayNames: ['NODES'], numberOfExpandedLevels: 1 \} \}|
```

To expand or collapse from ABAP, call `expandToLevel` or `collapseAll` on the
control by its id. Both exist on `sap.m.Tree` as well:

```abap
client->follow_up_action( val   = client->cs_event-control_by_id
                          t_arg = VALUE #( ( `tree` ) ( `expandToLevel` ) ( `3` ) ) ).
```

[`Z2UI5_CL_SMP_APP_545`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_545.clas.abap)
is a complete app with a sum per node, computed in ABAP. To choose between the
two trees, see
[Building a View](/cookbook/view/definition#choosing-a-control).

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Nested ABAP Table in a sap.m.Tree | [`Z2UI5_CL_SMP_APP_460`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_460.clas.abap) |
| Drag and Drop Nodes (A,C) | [`Z2UI5_CL_SMP_APP_461`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_461.clas.abap) |
| Inside a Dialog (C) | [`Z2UI5_CL_SMP_APP_462`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_462.clas.abap) |
| Editable Nodes with CustomTreeItem (C) | [`Z2UI5_CL_SMP_APP_463`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_463.clas.abap) |

<!-- samples:end -->
