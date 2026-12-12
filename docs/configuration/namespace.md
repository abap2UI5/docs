---
outline: [2, 3]
description: Install abap2UI5 and its add-ons in the registered namespace /Z2UI5/ - the namespace entry with its repair license in SE03, the branches standard-#z2ui5#, 702-#z2ui5# and cloud-#z2ui5# of every repository, the package, the ICF node and what the namespace cannot share a system with.
---
# Namespace /Z2UI5/

`/Z2UI5/` is the registered namespace of abap2UI5. Every repository of
abap2UI5 and its add-ons is published a second time with each object renamed
into it: `z2ui5_cl_ui5_client` becomes `/z2ui5/cl_ui5_client`. Install that
variant when your system takes third-party code only in a registered namespace,
or when objects in the customer namespace `Z…` are not wanted for something
you did not write.

The installation runs exactly like the original, with two differences: the
namespace has to be entered in the system before the first pull, and you pull
a branch with the namespace in its name instead of a release tag.

## 1. Enter the Namespace in the System

A system accepts objects of a namespace only once the namespace is known there.
abap2UI5 publishes the repair license of `/Z2UI5/`, so your system takes the
namespace as a recipient.

In transaction `SE03`, open *Administration* → *Display/Change Namespaces*,
switch to change mode, choose *New Entries* and enter:

| Field | Value |
|---|---|
| Namespace | `/Z2UI5/` |
| Namespace Role | `C` (recipient) |
| Repair License | `22919708320202455884` |
| Short Text | abap2UI5 is a framework for developing UI5 apps in ABAP |
| Owner | https://github.com/abap2UI5 |

Save the entry. Then set the namespace to modifiable: in `SE03`, open
*Administration* → *Set System Change Option* and change the entry
`/Z2UI5/` to *Modifiable*. Without it, abapGit cannot create the objects.

The repair license is the key of the installation. It lets a system receive
and repair objects of the namespace; the developer license, which only the
owner of a namespace holds, is not needed and not published.

::: details ABAP Cloud
On BTP ABAP Environment and S/4 Public Cloud there is no `SE03`. The namespace
has to be available in the system all the same, with the values of the table
above; how it is added there is up to the administrator of the system.
:::

## 2. Pull a Namespace Branch

Every repository has up to three branches in the namespace. abapGit writes the
slashes of a namespace as `#`, so the branch names carry `#z2ui5#`:

| Your system | Branch | Instead of |
|---|---|---|
| ABAP 7.50 or newer, on premise or private cloud | `standard-#z2ui5#` | the release tag `X.Y.Z` |
| ABAP 7.02 to 7.4x | `702-#z2ui5#` | the release tag `X.Y.Z-702` |
| BTP ABAP Environment or S/4 Public Cloud | `cloud-#z2ui5#` | the branch `cloud` |

In abapGit: *New Online*, the repository URL
`https://github.com/abap2UI5/abap2UI5`, then *Branch* → *Switch* and the
branch of your system. You can also type the branch name into the *Branch*
field. On ABAP Cloud, use abapGit for Eclipse, as in the
[Quickstart](/get_started/quickstart).

The package has to be in the namespace as well, for example
`/Z2UI5/FRAMEWORK`. abapGit names the packages below it by appending to its name
(`/Z2UI5/FRAMEWORK_01_02`), so keep the name short enough: a package name
has at most 30 characters.

The branches are built from `main` on every push - the same rename the
[build-rename workflow](/advanced/renaming#renaming) runs for a
name of your own. There are no release tags in the namespace. Pull again to
upgrade.

### What Changes in the Installation

| | Original | `/Z2UI5/` |
|---|---|---|
| Classes and interfaces | `z2ui5_cl_ui5_client` | `/z2ui5/cl_ui5_client` |
| Your apps implement | `z2ui5_if_app` | `/z2ui5/if_app` |
| ICF node of the endpoint | `/sap/bc/z2ui5` | `/sap/bc/z2ui5/ui5` |
| BSP for the launchpad | `Z2UI5` | `/Z2UI5/UI5` |
| HTTP service on ABAP Cloud | `Z2UI5` | `/Z2UI5/UI5` |

After the pull, activate the node in `SICF` as in the
[Quickstart](/get_started/quickstart#_2-activate-the-http-service), one level
deeper: `default_host` → `sap` → `bc` → `z2ui5` → `ui5`. The start page is
then served from `/sap/bc/z2ui5/ui5`.

Your own apps stay in your own namespace and implement `/z2ui5/if_app` in place
of `z2ui5_if_app`. Everything else of an app works as described in this
documentation, with the prefix `/z2ui5/` in front of each framework name.

## The Add-ons and Samples

Install the add-ons and samples you use from their namespace branch as well,
each in a package of the namespace. Their branches run on the abap2UI5 of the
namespace: every reference to abap2UI5, and to the add-ons they build on, is
renamed along. Do not mix: an add-on of a `z2ui5_` installation does not run
on `/z2ui5/`, and the other way round.

| Repository | `standard-#z2ui5#` | `702-#z2ui5#` | `cloud-#z2ui5#` |
|---|---|---|---|
| [`abap2UI5`](https://github.com/abap2UI5/abap2UI5) | yes | yes | yes |
| [`abap2UI5-ext`](https://github.com/abap2UI5/abap2UI5-ext) | yes | yes | yes |
| [`abap2UI5-local`](https://github.com/abap2UI5/abap2UI5-local) | yes | yes | yes |
| [`headless-frontend`](https://github.com/abap2UI5/headless-frontend) | yes | yes | yes |
| [`samples`](https://github.com/abap2UI5/samples) | yes | yes | yes |
| [`samples-controls`](https://github.com/abap2UI5/samples-controls) | yes | yes | yes |
| [`samples-stack`](https://github.com/abap2UI5/samples-stack) | yes | yes | - |
| [`abap-cloud-gui`](https://github.com/abap2UI5-addons/abap-cloud-gui) | yes | yes | yes |
| [`app-admin-cockpit`](https://github.com/abap2UI5-addons/app-admin-cockpit) | yes | yes | yes |
| [`app-basis-tools`](https://github.com/abap2UI5-addons/app-basis-tools) | yes | yes | yes |
| [`app-pdf-form-editor`](https://github.com/abap2UI5-addons/app-pdf-form-editor) | yes | yes | yes |
| [`app-sql-console`](https://github.com/abap2UI5-addons/app-sql-console) | yes | yes | yes |
| [`config-management`](https://github.com/abap2UI5-addons/config-management) | yes | yes | yes |
| [`connector-http`](https://github.com/abap2UI5-addons/connector-http) | yes | yes | - |
| [`connector-rfc`](https://github.com/abap2UI5-addons/connector-rfc) | yes | yes | - |
| [`custom-controls`](https://github.com/abap2UI5-addons/custom-controls) | yes | yes | yes |
| [`customer-frontend-extension`](https://github.com/abap2UI5-addons/customer-frontend-extension) | yes | yes | - |
| [`embed-excel`](https://github.com/abap2UI5-addons/embed-excel) | yes | yes | - |
| [`embed-teams`](https://github.com/abap2UI5-addons/embed-teams) | yes | yes | - |
| [`launchpad-kpi`](https://github.com/abap2UI5-addons/launchpad-kpi) | yes | yes | - |
| [`lock-manager`](https://github.com/abap2UI5-addons/lock-manager) | yes | yes | - |
| [`mcp-app-endpoint`](https://github.com/abap2UI5-addons/mcp-app-endpoint) | yes | yes | yes |
| [`rap-runtime`](https://github.com/abap2UI5-addons/rap-runtime) | yes | - | yes |
| [`ui-toolkit`](https://github.com/abap2UI5-addons/ui-toolkit) | yes | yes | yes |

A dash means the repository has no such variant at all, renamed or not. An
add-on that builds on another one, such as the apps on
[ui-toolkit](https://github.com/abap2UI5-addons/ui-toolkit), needs that one
from its namespace branch too.

### Everything in One Pull

[abap2UI5/distributions](https://github.com/abap2UI5/distributions) holds the
framework and three add-ons in one repository, already renamed. Its branches
`#z2ui5#-standard` and `#z2ui5#-cloud` are the same `/Z2UI5/` installation
in a single pull; the namespace entry of step 1 is needed for them as well.

## One or the Other

The `/Z2UI5/` installation and the original cannot be installed in the same
system. The namespace brings the ICF node `/sap/bc/z2ui5` as the parent of its
endpoint, and that is the node the original serves its handler from. To run
two installations side by side, rename the second one to a name of your own
instead: see [Namespaces, Renaming](/advanced/renaming).
