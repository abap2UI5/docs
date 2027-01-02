---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_313
  - z2ui5_cl_smps_app_319
  - z2ui5_cl_smps_app_475
  - z2ui5_cl_smps_app_476
  - z2ui5_cl_smps_app_477
  - z2ui5_cl_smps_app_478
  - z2ui5_cl_smps_app_479
  - z2ui5_cl_smps_app_493
description: SmartFilterBar, SmartTable, SmartForm and SmartChart from sap.ui.comp on an OData V2 service, the page variant with its smart_variant_init handshake, and variants for a classic FilterBar.
---
# Smart Controls

Smart controls from the `sap.ui.comp` library (SmartFilterBar, SmartTable, SmartForm, SmartField, SmartChart) build their UI from **OData V2 metadata**: a list report with variants needs no hand-built columns or filters.

::: warning SAPUI5 only
`sap.ui.comp` ships with SAPUI5 but not with OpenUI5: an app with smart controls needs a SAPUI5 bootstrap. See [UI5 Bootstrapping](/configuration/setup/ui5_bootstrapping).
:::

## Declaring the Namespaces

Smart controls live in `sap.ui.comp` sub-namespaces, each with its own `xmlns` on the root `View`. These three cover a list report:

```abap
    DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
        )->ele( n = `View` ns = `mvc`
            )->a( n = `xmlns`                        v = `sap.m`
            )->a( n = `xmlns:mvc`                    v = `sap.ui.core.mvc`
            )->a( n = `xmlns:smartFilterBar`         v = `sap.ui.comp.smartfilterbar`
            )->a( n = `xmlns:smartTable`             v = `sap.ui.comp.smarttable`
            )->a( n = `xmlns:smartVariantManagement` v = `sap.ui.comp.smartvariants` ).
```

`smartform`, `smartfield`, `smartchart` and `navpopover` are declared the same way. The data comes from an OData service, which becomes the default model of the view (see [OData](/cookbook/expert_more/odata)):

```abap
client->view_display( val                       = view->stringify( )
                      switch_default_model_path = `/sap/opu/odata/IWBEP/GWSAMPLE_BASIC/` ).
```

When the annotations are not in the metadata of the service, name their file
as well:

```abap
client->view_display( val                           = view->stringify( )
                      switch_default_model_path     = `/sap/opu/odata/sap/UI_PRODUCTLIST`
                      switch_default_model_anno_uri = `/sap/opu/odata/IWFND/CATALOGSERVICE;v=2/Annotations(TechnicalName='UI_PRODUCTLIST_VAN',Version='0001')/$value` ).
```

## Page Variant

A page variant is one `SmartVariantManagement` that stores the variants of the whole page. SmartFilterBar and SmartTable register with it through `smartVariant`, each with its own `persistencyKey`. `page` holds the `Page` element of the view:

```abap
    page->tag( n = `SmartVariantManagement` ns = `smartVariantManagement`
        )->a( n = `id`             v = `pageVariantId`
        )->a( n = `persistencyKey` v = `PageVariantPKey` ).

    page->tag( n = `SmartFilterBar` ns = `smartFilterBar`
        )->a( n = `id`             v = `smartFilterBar`
        )->a( n = `entitySet`      v = `ProductSet`
        )->a( n = `smartVariant`   v = `pageVariantId`
        )->a( n = `persistencyKey` v = `SmartFilterPKey` ).

    page->tag( n = `SmartTable` ns = `smartTable`
        )->a( n = `id`                     v = `smartTable`
        )->a( n = `smartFilterId`          v = `smartFilterBar`
        )->a( n = `smartVariant`           v = `pageVariantId`
        )->a( n = `entitySet`              v = `ProductSet`
        )->a( n = `initiallyVisibleFields` v = `ProductID,Name,Category,Price`
        )->a( n = `useVariantManagement`   v = `true`
        )->a( n = `persistencyKey`         v = `SmartTablePKey` ).
```

Two requirements fail without a message:

- **`persistencyKey`.** A SmartTable without it ignores `useVariantManagement` and shows no variant management, also when it stands alone.
- **The layered repository.** Variants are stored through `sap.ui.fl`, which calls `/sap/bc/lrep` unless the UI5 bootstrap names another storage. When this `SICF` node is not active, no variant can be saved.

Without an annotated `UI.LineItem` the SmartTable starts with no columns: name the columns to show in `initiallyVisibleFields`.

### The `SMART_VARIANT_INIT` Handshake

A page variant works only after `initialise( )` on the variant management, which a UI5 controller would call. Without it, saving a variant fails in `sap.ui.fl` and stored variants are never loaded. In abap2UI5, the frontend action `smart_variant_init` does this. Call it right after `view_display( )`, in the same branch:

```abap
client->follow_up_action( val   = client->cs_event-smart_variant_init
                          t_arg = VALUE #( ( `pageVariantId` ) ( `smartFilterBar` ) ) ).
```

`t_arg` is positional: the id of the `SmartVariantManagement`, then optionally the id of the personalizable control — here the `SmartFilterBar`; the default is the first control that registers itself. Pass the id: without one the action waits up to five seconds for a registration, which needs the OData metadata, then gives up with an error in the browser console.

### Conditions as an ABAP Range: `SmartMultiInput`

A `SmartMultiInput` with `supportRanges` lets the user enter conditions like a
selection screen. The invisible control `z2ui5:SmartMultiInputExt` brings them
into a table, and writes the table back into the field after a rebuild:

```abap
" PUBLIC SECTION
TYPES: BEGIN OF ty_s_range,
         exclude      TYPE abap_bool,
         operation    TYPE string,
         value1       TYPE string,
         value2       TYPE string,
         keyfield     TYPE string,
         tokentext    TYPE string,
         tokenlongkey TYPE string,
       END OF ty_s_range.
DATA mt_range TYPE STANDARD TABLE OF ty_s_range WITH EMPTY KEY.
```

```abap
)->tag( n = `SmartMultiInputExt` ns = `z2ui5`
    )->a( n = `multiInputId` v = `productType`
    )->a( n = `rangeData`    v = client->_bind( val = mt_range switch_default_model = abap_true )
    )->a( n = `change`       v = client->_event( `RANGE_CHANGED` )

)->tag( n = `SmartMultiInput` ns = `smi`
    )->a( n = `id`                v = `productType`
    )->a( n = `value`             v = `{ProductType}`
    )->a( n = `entitySet`         v = `ProductType_2`
    )->a( n = `supportRanges`     v = `true`
    )->a( n = `enableODataSelect` v = `true` )
```

The view declares `xmlns:z2ui5="z2ui5.cc"` and
`xmlns:smi="sap.ui.comp.smartmultiinput"`. `operation` is the UI5 name of the
condition (`EQ`, `BT`, `Contains`, `StartsWith`, …), not an ABAP option:
`Contains` becomes `CP` with `*` around `value1`. An operation that starts with
`Not` is the positive one with the sign turned round. `Z2UI5_CL_SMPS_APP_319`
has the complete mapping.

## Classic FilterBar with Variants

A **classic** `sap.ui.comp.filterbar.FilterBar` does not register with a variant management itself. The frontend action `filter_bar_variant_init` connects the two, including the callbacks a UI5 controller would contain (`registerFetchData`, `registerApplyData`, `registerGetFiltersWithValues`) and the mark for a changed variant:

```abap
client->follow_up_action( val   = client->cs_event-filter_bar_variant_init
                          t_arg = VALUE #( ( `variantId` ) ( `filterBarId` ) ) ).
```

`t_arg` is positional: the id of the `SmartVariantManagement` and the id of the `FilterBar`. A variant stores the `value` of each filter control, so a control without that property, such as `CheckBox` or `Select`, is not part of it.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Smart Table and Variants — with variant management - UI_PRODUCTLIST | [`Z2UI5_CL_SMPS_APP_313`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_313.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |
| Smart Multi Input — UI conditions mapped 1:1 onto an ABAP range table | [`Z2UI5_CL_SMPS_APP_319`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_319.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |
| SmartField in a SmartForm — the price of one product read from the service - its label and its type come from the metadata - GWSAMPLE_BASIC | [`Z2UI5_CL_SMPS_APP_475`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_475.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |
| SmartForm, editable toggle — a form of product and supplier fields with a switch between display and edit - what is typed is not saved - GWSAMPLE_BASIC | [`Z2UI5_CL_SMPS_APP_476`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_476.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |
| SmartFilterBar and SmartTable — the filter bar builds its fields and the table its columns from the metadata, and one drives the other - GWSAMPLE_BASIC | [`Z2UI5_CL_SMPS_APP_477`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_477.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |
| Page Variant Management — one variant that saves the filter bar and the table together - GWSAMPLE_BASIC | [`Z2UI5_CL_SMPS_APP_478`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_478.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |
| SmartChart with NavPopover — an analytical service - you supply the path | [`Z2UI5_CL_SMPS_APP_479`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_479.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |
| classic FilterBar variants — no service needed - the data is ABAP | [`Z2UI5_CL_SMPS_APP_493`](https://github.com/abap2UI5/samples-stack/blob/main/src/02/z2ui5_cl_smps_app_493.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `02-smart-controls` |

<!-- samples:end -->
