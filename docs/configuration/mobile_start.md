---
outline: [2, 4]
description: abap2UI5 apps as tiles in SAP Mobile Start on iOS and Android, mirrored from the SAP Build Work Zone site with no extra development.
---
# Mobile Start

SAP Mobile Start, SAP's native launcher app for iOS and Android, shows your abap2UI5 apps as tiles. It mirrors the content of your SAP Build Work Zone site, so no extra development is needed.

## Setup

1. Complete the [BTP Build Work Zone](/configuration/btp) setup: destination to your ABAP system, deployed connector app, and the app added as Work Zone content.
2. Enable **SAP Mobile Start** for your Work Zone site (Site Settings) and connect the Mobile Start app on the device to the site — typically by scanning the QR code from the site's settings page.
3. Every abap2UI5 tile that is assigned to the user's role in Work Zone appears in Mobile Start; tapping it opens the app.

Since abap2UI5 views are responsive UI5 controls, most apps work on phones as they are — check layouts with narrow screens in mind (see the [Device Model](/cookbook/model/device_model) page for adapting views to the device).

## Background
The steps above are complete on their own. The article they come from has a screenshot of every dialog: [Setup SAP Mobile Start](https://www.linkedin.com/pulse/abap2ui5-integration-sap-business-technology-platform-33-setup-uzure/).
