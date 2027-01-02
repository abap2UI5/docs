---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_481
  - z2ui5_cl_smps_app_482
  - z2ui5_cl_smps_app_483
  - z2ui5_cl_smps_app_484
description: Embed abap2UI5 apps as tiles in the SAP Fiori Launchpad on S/4HANA on-premise or private cloud - installation, target mapping, launchpad features, KPIs and troubleshooting.
---
# Fiori Launchpad

Embed your abap2UI5 apps into the SAP Fiori Launchpad (FLP) on S/4 On-Premise or Private Cloud. Each app appears as a regular tile; inside the Launchpad shell, abap2UI5 apps can set their title, read startup parameters, and participate in cross-app navigation like any other Fiori app.

## Installation

The Launchpad starts abap2UI5 from the UI5 ABAP repository of your system: the BSP `Z2UI5`, app `z2ui5`. The abapGit pull that installs the framework brings it (from 1.151.0 on). The downported branch `702` has no BSP: the app needs a newer UI5 than releases below 7.50 ship. For ABAP Cloud see [S/4 Public Cloud](/configuration/s4_public_cloud).

After the pull:

1. In `SICF`, activate the node of the framework, `/sap/bc/z2ui5`, and the two of the BSP, `/sap/bc/ui5_ui5/sap/z2ui5` and `/sap/bc/bsp/sap/z2ui5`.
2. Update the app index ([Troubleshooting](#troubleshooting)).
3. Create a target mapping and a tile (next section).

The BSP carries no copy of the frontend. It loads it from the node (`?z2ui5-bundle`) at run time, so it needs nothing after an abap2UI5 update. The browser asks the node on every page load whether its cached copy is still current and downloads the frontend again only when it changed.

If an abapGit repository on your system still points at abap2UI5/frontend, where the BSP came from before 1.151.0, see [Coming from the frontend repository](/configuration/installation#frontend-branches).

## Target Mapping
The BSP ships one inbound of its own, `z2ui5-display` (semantic object `z2ui5`, action `display`), which opens the start page of abap2UI5. To give one app a tile of its own, create a target mapping for it. The parameter `app_start` decides which app starts — replace `Z2UI5_CL_MY_APP` with your app class. The semantic object is yours to choose; the name of the app class keeps the targets apart:
- Semantic Object: `Z2UI5_CL_MY_APP`
- Action: `display`
- URL: `/sap/bc/ui5_ui5/sap/z2ui5`
- ID: `z2ui5`
- Parameter: `app_start / Z2UI5_CL_MY_APP`

Maintain the target mapping and its tile in a catalog, with the Launchpad Designer (`/UI2/FLPD_CUST`) or, on newer releases, the Launchpad App Manager (`/UI2/FLPAM`); the application type is *SAPUI5 Fiori App*. Users see the tile once the catalog is assigned to one of their roles in `PFCG`.

## Launchpad Features

The [samples](#working-samples) at the end of this page show each feature in a runnable class.

### Detect the Launchpad Context
`client->get( )-check_launchpad_active` tells whether the app runs inside a Launchpad — to hide your own page header or to guard Launchpad-only features:

```abap
IF client->get( )-check_launchpad_active = abap_false.
  client->message_box_display( `This feature needs the Launchpad.` ).
ENDIF.
```

### Set the Title Dynamically
`cs_event-set_title` sets the title of the browser tab and, inside the Launchpad from 1.151.0 on, of the shell as well:

```abap
client->follow_up_action(
    val   = z2ui5_if_client=>cs_event-set_title
    t_arg = VALUE #( ( `My Dynamic Title` ) ) ).
```

`cs_event-set_title_launchpad` sets the shell title only. [Title](/cookbook/browser_interaction/title) has both in detail.

### Read Startup Parameters
`client->get_start_param( )` (from 1.151.0 on) reads one start parameter, whichever way the app was started: the URL query first, then the launchpad's startup parameters from the target mapping, then the query of the launchpad intent in the hash. The name is matched in any case; the value comes back as the source carries it, and empty when no source has the parameter:

```abap
DATA(lv_product) = client->get_start_param( `PRODUCT` ).
```

The parameters stay readable on every later roundtrip and in every app the user navigates to. To list all startup parameters of the launchpad, read the name/value pairs in `client->get( )-t_comp_params`; here the name keeps the spelling of the target mapping:

```abap
LOOP AT client->get( )-t_comp_params INTO DATA(ls_param).
  " ls_param-n is the name, ls_param-v the value
ENDLOOP.
```

### Cross App Navigation

Navigating between Fiori apps goes through the Launchpad's own cross-app
navigation rather than through an abap2UI5 roundtrip, so the shell's history
and back button keep working. The intent, the parameters and the way back are
on [Launchpad Navigation](/cookbook/event_navigation/navigation/cross_app).

## Troubleshooting
When a tile does not open, first check that the three nodes from [Installation](#installation) are active. An installation via abapGit can also leave stale caches. To clear them:

### Cache Management

1. Recalculate the app index of z2ui5 with report `/UI5/APP_INDEX_CALCULATE`
<img width="537" height="170" alt="App index calculation report selection screen" src="https://github.com/user-attachments/assets/50c505ab-c58e-46a6-999e-67c4e4cdb929" />
<img width="473" height="282" alt="App index calculation report output" src="https://github.com/user-attachments/assets/81f8feae-fcfe-4175-aa91-28ce8d681539" />

2. Recalculate the index of the distribution layer with report `/UI5/APP_INDEX_CALCULATE` (if the tab isn't visible, switch to another tab first — it usually shows up after that)
<img width="661" height="219" alt="Distribution layer tab in app index calculation report" src="https://github.com/user-attachments/assets/3fce0f2e-96f9-4487-9226-7940336582b1" />
<img width="525" height="271" alt="Distribution layer recalculation output" src="https://github.com/user-attachments/assets/dc149874-6731-496d-90bf-79cb83d8c97d" />

3. Clear HTTP caches in transaction `SMICM`
<img width="726" height="365" alt="HTTP cache invalidation in transaction SMICM" src="https://github.com/user-attachments/assets/497b7677-8009-472e-9b50-34719105a12e" />

4. Clear browser caches and hard reload

### Manual Deployment
If clearing caches doesn't fix it, push the frontend app manually:

1. Build the app the BSP is written from: the folder `app_source` of abap2UI5, with `npm install` and `npm run build`. Its `dist` folder is what to push. If `npm install` finds no matching version of `@abap2ui5/embed-control`, see the note on [S/4 Public Cloud](/configuration/s4_public_cloud#_4-deploy-the-ui5-app-optional) and use the folder `app_source` in place of `app`.

2. Use the SAP program `/UI5/UI5_REPOSITORY_LOAD` to push the app to the server, as `Z2UI5`.
<img width="942" height="858" alt="UI5 Repository Load program for manual frontend deployment" src="https://github.com/user-attachments/assets/2eac29f4-596e-4bab-8a17-7a8f86630b95">

## Launchpad KPIs

The launchpad-kpi add-on shows a number of your app, such as its open items, on the Launchpad tile. It is Standard ABAP only. Pull its branch `standard` with abapGit, or `702` below 7.50.

<svg class="a2ui5-mark" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" aria-hidden="true"><path fill="currentColor" d="M12 .297c-6.63 0-12 5.373-12 12 0 5.303 3.438 9.8 8.205 11.385.6.113.82-.258.82-.577 0-.285-.01-1.04-.015-2.04-3.338.724-4.042-1.61-4.042-1.61C4.422 18.07 3.633 17.7 3.633 17.7c-1.087-.744.084-.729.084-.729 1.205.084 1.838 1.236 1.838 1.236 1.07 1.835 2.809 1.305 3.495.998.108-.776.417-1.305.76-1.605-2.665-.3-5.466-1.332-5.466-5.93 0-1.31.465-2.38 1.235-3.22-.135-.303-.54-1.523.105-3.176 0 0 1.005-.322 3.3 1.23.96-.267 1.98-.399 3-.405 1.02.006 2.04.138 3 .405 2.28-1.552 3.285-1.23 3.285-1.23.645 1.653.24 2.873.12 3.176.765.84 1.23 1.91 1.23 3.22 0 4.61-2.805 5.625-5.475 5.92.42.36.81 1.096.81 2.22 0 1.606-.015 2.896-.015 3.286 0 .315.21.69.825.57C20.565 22.092 24 17.592 24 12.297c0-6.627-5.373-12-12-12"/></svg> [Repository](https://github.com/abap2UI5-addons/launchpad-kpi)

### Functionality
<img width="800" height="328" alt="Launchpad KPI tiles showing dynamic count values" src="https://github.com/abap2UI5/abap2UI5-connector_launchpad_kpi/assets/102328295/c7db9e46-6876-40d8-a632-be79e2fbcb91">
<br>

### Approach
The tile calls an OData service of the add-on, and the service asks your class for the number.

(1/3) The add-on brings the interface `z2ui5_if_lp_kpi`. Its `count` method returns the KPI as an integer; `filter` is the value of the optional condition `FILTER` in the tile's URL, exactly as sent, and empty without one:
```abap
INTERFACE z2ui5_if_lp_kpi
  PUBLIC.

  METHODS count
    IMPORTING
      filter        TYPE string
    RETURNING
      VALUE(result) TYPE i.

ENDINTERFACE.
```
(2/3) Implement the interface in your app class next to `z2ui5_if_app`. The `count` method holds the KPI logic (e.g., counting open items from the database):
<!-- playground: no Run button — z2ui5_if_lp_kpi lives in abap2UI5-addons, which the playground does not carry -->
```abap
CLASS zcl_my_kpi_app DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_lp_kpi.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_my_kpi_app IMPLEMENTATION.

  METHOD z2ui5_if_lp_kpi~count.
    "kpi calculation...
    result = 10.
  ENDMETHOD.

  METHOD z2ui5_if_app~main.
    "abap2UI5 app logic here...
  ENDMETHOD.

ENDCLASS.
```
(3/3) Activate the OData service `Z2UI5_PROXY_KPI_SRV` once in `/IWFND/MAINT_SERVICE` (system alias `LOCAL`). Then configure the tile with this endpoint, which names your class:
```text
.../sap/opu/odata/sap/Z2UI5_PROXY_KPI_SRV/ENTITYCollection/$count?$filter=CLASS eq 'zcl_my_kpi_app'
```
To pass a value to `count`, append `and FILTER eq '<value>'`. A call the service cannot answer - no such class, the interface missing, an exception in `count` - gets HTTP 400 with the reason, never a number. To test the service alone, call the URL with the add-on's sample class `z2ui5_cl_lp_kpi_hello`.

## Background
The steps above are complete on their own. The article series they come from has a screenshot of every dialog:
- [Installation & Configuration](https://www.linkedin.com/pulse/copy-abap2ui5-host-your-apps-sap-fiori-launchpad-abap2ui5-ocn2e/)
- [Features: Title, Parameters, Navigation](https://www.linkedin.com/pulse/abap2ui5-host-your-apps-sap-fiori-launchpad-23-features-abap2ui5-upche/)
- [Integration of KPIs](https://www.linkedin.com/pulse/abap2ui5-host-your-apps-sap-fiori-launchpad-33-kpis-abap2ui5-uuxxe/)

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Read Startup Parameters — what the tile passed in - client->get( )-t_comp_params | [`Z2UI5_CL_SMPS_APP_481`](https://github.com/abap2UI5/samples-stack/blob/main/src/09/z2ui5_cl_smps_app_481.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `09-launchpad` |
| Set Shell Title — follow_up_action( cs_event-set_title_launchpad ) | [`Z2UI5_CL_SMPS_APP_482`](https://github.com/abap2UI5/samples-stack/blob/main/src/09/z2ui5_cl_smps_app_482.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `09-launchpad` |
| Cross-App Navigation Sender — hands two values over to another tile | [`Z2UI5_CL_SMPS_APP_483`](https://github.com/abap2UI5/samples-stack/blob/main/src/09/z2ui5_cl_smps_app_483.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `09-launchpad` |
| Cross-App Navigation Receiver — reads them back out of its startup parameters | [`Z2UI5_CL_SMPS_APP_484`](https://github.com/abap2UI5/samples-stack/blob/main/src/09/z2ui5_cl_smps_app_484.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `09-launchpad` |

<!-- samples:end -->
