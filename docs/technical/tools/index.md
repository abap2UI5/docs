---
outline: [2, 4]
description: The open-source projects abap2UI5 is built with - abapGit, ajson, S-RTTI, abaplint, open-abap, abap-cleaner, abapmerge - and what each one does for the framework.
---
# Toolchain

abap2UI5 is built with, and ships parts of, these open-source ABAP projects.
Four have a page of their own, the rest a section below.

| Project | What it does for abap2UI5 |
| --- | --- |
| [abapGit](/technical/tools/abapgit) | Version control, and the way the framework and every app are installed |
| [ajson](/technical/tools/ajson) | All JSON between the browser and the backend, from NetWeaver 7.02 to ABAP Cloud |
| [S-RTTI](/technical/tools/srtti) | Serializing app instances that hold data typed at runtime |
| [abaplint](/technical/tools/abaplint) | Static analysis on every pull request, the 7.02 downport and the namespace renaming |
| [open-abap](#open-abap) | Running ABAP without a system: the unit tests, the frontend tests, the playground |
| [abap-cleaner](#abap-cleaner) | The formatting of the framework's source |
| [abapmerge](#abapmerge-and-abap2ui5-local) | The single-file build, abap2UI5-local |

## open-abap

abap2UI5 uses [open-abap](https://github.com/open-abap) to run unit tests and
frontend tests, and to execute samples in the browser without a backend. The
[playground](https://abap2ui5.github.io/browser-playground/) and the
[MCP server](/advanced/mcp_server) run the framework on it.

## abap-cleaner

The [abap-cleaner](https://github.com/SAP/abap-cleaner) tool formats the
abap2UI5 source code. Use this
[profile](https://github.com/abap2UI5/abap2UI5/blob/main/.github/cleaner-profile.cfj)
to match the project standards.

## abapmerge and abap2UI5-local

The [abapmerge](https://github.com/larshp/abapmerge) tool merges ABAP
includes into a single file. The [abap2UI5-local](https://github.com/abap2UI5/abap2UI5-local) build uses it to bundle all framework classes into one HTTP handler class. The build has two database tables of its own, `z2ui5_t_99` and `z2ui5_t_98`, separate from a normal installation's tables. The result is a self-contained copy of abap2UI5 that runs next to any other abap2UI5 installation on the same system. Use it for a demo, a workshop, or an app that has to carry its own framework version. The repository has the details.
