---
outline: [2, 4]
description: Guides for the tasks that come up in real projects. Each one is a whole job from the first click to the saved data, built from cookbook chapters and backed by a sample you can install.
---
# Everyday Work

The [steps of the Tutorial](/tutorials/) teach one concept at a time, the
[Cookbook](/cookbook/) answers one question per chapter. A real job - an
import, a mass change, an approval screen - needs several of them, in the
right order, against a business object with its own rules.

Each guide walks through one such job from start to finish: what the user
sees, which roundtrip does what, where the business logic stays, and what goes
wrong in practice. It links the cookbook chapters it is built from and ends
with a sample to pull with abapGit.

## Guides

### Without RAP

These three work on any system that has the named library or service. Start
here if you come from classic reports.

| Guide | The job | Needs |
|---|---|---|
| [Report and Export](/tutorials/everyday/report_export) | A selection as range tables, one `SELECT`, a total, and the rows on the screen as an `.xlsx` download | XCO XLSX for the export (ABAP Cloud, or on-premise 2023 and later) |
| [Send by Mail](/tutorials/everyday/send_by_mail) | A mail form next to the data, the attachment written when sending, a clear answer whether the mail left | `cl_bcs_mail_message` (ABAP Cloud, or on-premise 2023 and later) and outbound mail configured |
| [Print Forms as PDF](/tutorials/everyday/print_forms) | Render an existing Adobe Form into a PDF instead of a printer, one file or a ZIP of several | Adobe Document Services (on-premise) |

### With a RAP Business Object

These six need RAP. The *Needs* column names the release each one starts from.

| Guide | The job | Needs |
|---|---|---|
| [Excel Import into RAP](/tutorials/everyday/excel_import_rap) | Upload an `.xlsx` file, check every row, create the rows in a RAP business object and show each refusal on its row | XCO XLSX (ABAP Cloud, or on-premise 2023 and later), a RAP business object |
| [Mass Change](/tutorials/everyday/mass_change) | Select many rows, describe the change once, preview old and new values, save all with one `UPDATE` | a RAP business object (1909 and later) |
| [Approval Worklist](/tutorials/everyday/approval_worklist) | Show what waits for a decision, accept or reject several items at once through the business object's actions | a RAP business object with actions (1909 and later) |
| [Concurrent Editing](/tutorials/everyday/concurrent_editing) | Let two users edit the same instance without a lock while typing, and refuse a save over a change the user has not seen | a RAP business object with an ETag field (1909 and later) |
| [File Attachments](/tutorials/everyday/file_attachments) | Store files in a business object, list them without their content, download and delete by key | a deep action parameter (ABAP Platform 2025 or ABAP Cloud) |
| [React to Changes](/tutorials/everyday/react_to_changes) | Log, notify or follow up whenever a business object changes, whoever changed it | RAP business events (ABAP Platform 2021 or ABAP Cloud) |

## Getting the Sample

Every guide names the package of its sample in
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack), for
example package `03`. Each package has a branch of its own, named after the
package number (`03-rap`, `05-business-events`, …), so the whole repository
is not needed. abap2UI5 has to be [installed](/get_started/quickstart)
first:

1. In abapGit, create a *New Online* repository with the URL
   `https://github.com/abap2UI5/samples-stack`.
2. Choose the branch of the package the guide names, then pull and activate.
3. For a sample on travels (branches `03-rap` and `13-excel-email`), create
   the demo data: start the overview app `?app_start=z2ui5_cl_smps_app_000` and
   press *Regenerate Demo Data*. Until then the travel list is empty. The
   button deletes every travel first, yours included.
4. Start the sample class with `?app_start=<class>`, as on the
   [Hello World](/get_started/hello_world#starting-an-app-by-url) page.

The README of the repository lists every branch and the release each one needs.

## Suggest a Guide

A guide belongs here when the job is common, takes more than one cookbook
chapter, and contains a decision that is easy to get wrong the first time:
all or nothing versus row by row, a draft versus an active instance, where a
check belongs. Suggest one in the
[discussions](https://github.com/abap2UI5/abap2UI5/discussions).
