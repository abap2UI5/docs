---
outline: [2, 4]
description: The Z2UI5_ prefix and the package layout of abap2UI5, and how the build-rename workflow installs the framework a second time under your own prefix or namespace.
---
# Namespaces, Renaming

Everything abap2UI5 installs carries one prefix: `Z2UI5_`. The first half of
this page covers the prefix and the naming scheme under it, the second half
installing abap2UI5 under a *different* prefix, which allows several
installations in one system.

## The `z2ui5` Namespace

### Why a Prefix and Not a Package
ABAP has no package manager. Every object abapGit pulls is created **globally**
in the system, so only the name keeps two installations apart. The whole
framework — classes, interfaces, exception classes and DDIC tables — therefore
carries the same prefix.

`Z2UI5_` is reserved for abap2UI5 and the projects of its ecosystem. Name your
own apps in your own customer namespace (`Z…` / `Y…`), and never add an object
to `Z2UI5_` yourself: the next upgrade may ship an object of that name, and
abapGit will overwrite yours.

| Object type | Pattern | Example |
|---|---|---|
| Class | `z2ui5_cl_*` | `z2ui5_cl_ui5_http_handler` |
| Interface | `z2ui5_if_*` | `z2ui5_if_app` |
| Exception class | `z2ui5_cx_*` | `z2ui5_cx_ui5_util_error` |
| DDIC table | `z2ui5_t_*` | `z2ui5_t_01` |

### The Second Segment
The abap2UI5 repositories share the scheme
`z2ui5_<type>_<segment>_<object>`:

```
z2ui5 _ cl _ ui5 _ http_handler
  │      │     │       │
  │      │     │       └── what it is
  │      │     └────────── which project and layer it comes from
  │      └──────────────── object type: cl, if, cx, t
  └─────────────────────── the namespace
```

`Z2UI5_` is shared by the framework *and* every ecosystem project — samples,
add-ons and control libraries install under it, into the same system, from
separate repositories. The segment keeps them from colliding.

**Inside the framework installation:**

| Segment | Meaning |
|---|---|
| *(none)* — `z2ui5_if_app`, `z2ui5_if_client` | **The public API.** Both interfaces carry no segment: they are the contract and do not move between layers |
| `ui5` | The framework itself — the engine and the shipped apps (`z2ui5_cl_ui5_handler`, `z2ui5_cl_ui5_srv_draft`, `z2ui5_cl_ui5_app_start`), plus the released classes and interfaces of `src/02` that carry it (`z2ui5_cl_ui5_http_handler`, `z2ui5_cl_ui5_view_builder`, `z2ui5_cl_ui5_headless`, `z2ui5_cl_ui5_test` ([deprecated](/resources/deprecations#ui5-test)), `z2ui5_if_ui5_exit`, `z2ui5_if_ui5_monitor`) |
| `ui5f` | The UI5 **f**rontend, embedded as ABAP string constants and **generated** — never edit one by hand, the next build overwrites it |
| `ui5_ajs`, `ui5_srt` | [ajson](/technical/tools/ajson) and [S-RTTI](/technical/tools/srtti), mirrored from their upstream projects under this namespace (`z2ui5_cl_ui5_ajs`, `z2ui5_cl_ui5_srt_class`) |
| `util`, `pop`, `xml_view` | Frozen, shipped from [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) — see [Deprecations](/resources/deprecations) |

**Everything else that installs under `Z2UI5_`:**

| Segment | Project |
|---|---|
| `smp` | [samples](https://github.com/abap2UI5/samples) — the sample catalog, `z2ui5_cl_smp_app_*` |
| `smps` | [samples-stack](https://github.com/abap2UI5/samples-stack) — full-stack samples |
| `smpc` | [samples-controls](https://github.com/abap2UI5/samples-controls) — control samples |
| `utk` | [ui-toolkit](https://github.com/abap2UI5-addons/ui-toolkit) — the popups, layouts and select-options [add-on](/resources/addons) |
| `popup` | [legacy-popups](https://github.com/abap2UI5-addons/legacy-popups) — the popups add-on ui-toolkit replaced, see [Deprecations](/resources/deprecations) |
| `cci` | [custom-controls](https://github.com/abap2UI5-addons/custom-controls) — custom controls shared with the community |
| `ccc` | [customer-frontend-extension](https://github.com/abap2UI5-addons/customer-frontend-extension) — the template for **your own** frontend artifacts |

The segment names the repository an object was pulled from. One exception:
frozen code keeps the segment it started with. abap2UI5-ext ships the `util`,
`pop` and `xml_view` objects that left the framework under the names they had
there.

::: tip The segment can reach the frontend too
For the two custom-control repositories the segment also names the
resourceRoot of their controls. `cci` loads under the root `z2ui5_cci`, served
by the abap2UI5 endpoint out of the add-on's classes. `ccc` ships the BSP
`Z2UI5_CCC` under `z2ui5_ccc`. abap2UI5 reserves both roots in its
`manifest.json`, so those controls load without patching any framework file.
The two differ in the last letter only, and a typo in a view's `xmlns:` shows
only as a failed module request in the browser console: when a custom control
does not render, check that letter first.
:::

Only the public API - the objects of `src/02` below - is a contract.
Everything else may be restructured in any release.

::: tip Enforced, not just documented
The framework's CI check `.github/scripts/object-naming-gate.mjs`
(`npm run check:naming`) fails the build when a new object lacks the `ui5` /
`ui5f` segment. The public API is exempt. abaplint's own naming rule only
checks the `Z2UI5_` prefix, so without that check a new segment would drift in
unnoticed.
:::

### Package Layout
abapGit is configured with `FOLDER_LOGIC=PREFIX`, so the folders of a
repository become the package hierarchy in your system. For the framework
repository:

| Package | Contents |
|---|---|
| `src/00/` | External libraries — ajson (`src/00/01`), S-RTTI (`src/00/02`) and the framework's own utility classes (`src/00/03`) |
| `src/01/` | Internal use only — draft persistence, request handling, event routing, binding, and the generated frontend |
| `src/02/` | The released API — `z2ui5_if_app`, `z2ui5_if_client`, `z2ui5_cl_ui5_http_handler`, `z2ui5_cl_ui5_view_builder`, `z2ui5_cl_ui5_headless`, `z2ui5_if_ui5_exit`, `z2ui5_if_ui5_monitor`, and `z2ui5_cl_ui5_test` ([deprecated](/resources/deprecations#ui5-test)) |
| `src/03/` | The service — the ICF node `/sap/bc/z2ui5`, its handler `z2ui5_cl_ui5_icf_handler`, and the BSP `Z2UI5` for the launchpad. The branch `cloud` carries another package in its place ([Deployment Scenarios](/configuration/installation#frontend-branches)) |

The package says whether you may use a class: `src/02` yes, `src/01` and
`src/03` no.

### Name Length
ABAP object names are limited to 30 characters. Every object name in `src/`
stays at **25 characters or less**; the remaining five are headroom for
renaming — a namespace of up to 10 characters replaces the 5-character `z2ui5`
and still fits into 30.

The generated frontend classes therefore carry short names like
`z2ui5_cl_ui5f_bundle` and `z2ui5_cl_ui5f_preload`: the generator caps them and
fails rather than truncating silently.

### The Frontend Namespace
`z2ui5` exists a second time in the browser, as the UI5 module namespace: a
**different namespace that shares the name**, not an ABAP object:

| Form | Example |
|---|---|
| Module IDs | `z2ui5/core/Server`, `z2ui5/model/formatter` |
| Custom control XML namespace | `xmlns:z2ui5="z2ui5.cc"` → `z2ui5/cc/<Name>` |
| Reserved sibling roots | `z2ui5_cci` (served by the endpoint) and `z2ui5_ccc` (served by its BSP), see above |

From 1.153.0 on a rename gives the installation a UI5 namespace of its own:
the name itself for a plain name (`ZMYUI5` → `zmyui5`), `ns` plus the name for
a registered namespace (`/CA2UI5/` → `nsca2ui5`, `/Z2UI5/` → `nsz2ui5`). The
generated frontend and the BSP carry it: the module IDs
(`zmyui5/core/Server`), the component `zmyui5.Component`, the app id and
semantic object `zmyui5` and the inbound `zmyui5-display`.

The names an app writes into a view stay `z2ui5` in every installation: the
custom controls (`xmlns:z2ui5="z2ui5.cc"`) and the modules
`z2ui5/model/formatter` and `z2ui5/model/clipboard`. The frontend maps them
onto its own namespace before it builds the view, so an app needs no change.
The two sibling roots keep their names as well.

The Fiori launchpad is one page for the whole session, and the UI5 loader
holds one module per name. The namespace per installation is what lets an app
of one renamed installation and an app of another one, of a different
version, each run on its own frontend there. The generated frontend is tested
for that; two installations in one launchpad session on a system are not yet.

An installation renamed before 1.153.0 still has the component and the
semantic object `z2ui5`. The upgrade gives it the new ones, so change the
[target mappings](/configuration/launchpad) of its tiles with it.

### Your Own Objects
The framework's naming does not apply to your apps. An app is a class in your
own namespace that implements `z2ui5_if_app`:

```abap
CLASS zcl_my_app DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.
```

The names of the released API — `z2ui5_if_app`, `z2ui5_if_client`,
`z2ui5_cl_ui5_view_builder` — are the only places the framework's ABAP
namespace reaches into your code, and the part that changes when you rename
the installation your app runs on.

## Renaming

Reasons to install abap2UI5 under a different prefix:
- Different modules, e.g., `z2ui5_sd`, `z2ui5_mm`
- Release-specific naming, e.g., `z2411`, `z2502`
- One installation per app, e.g., `z2ui5app1`, `z2ui5app2`

The name has at most 10 characters, e.g., `zabap2ui5`.

### Why Rename?
Objects are global, so a system holds only **one** version of abap2UI5 and
every app in the system uses it. Pulling the latest version can then break
existing apps: public API changes are kept to a minimum, but not avoided
entirely.

Renaming installs abap2UI5 several times under different namespaces in the
same system, each upgraded at its own pace. It is not a package manager. An
app implements the renamed app interface, e.g., `z2ui5_sd_if_app` or
`z2411_if_app` instead of `z2ui5_if_app`.

### How It Works
[abaplint](https://abaplint.org) renames ABAP artifacts across a whole
repository. Rename patterns (old name → new name, including regular
expressions) go into an abaplint configuration. `abaplint --rename` then
rewrites every class, interface and reference and writes the result to an
output folder:

```jsonc [abaplint.json]
"rename": {
  "output": "output",
  "patterns": [
    { "type": "CLAS|INTF|TABL", "oldName": "z2ui5(.*)", "newName": "zmyns$1" }
  ]
}
```

The ICF node and the BSP are object types this rename does not cover. The
workflow `build-rename` below renames them as well, so its result is a complete
installation: install it side by side with the original, or ship it inside your
product. The abap2UI5 CI runs the same rename on every pull request, so the
codebase stays renameable.

### Step-by-Step Guide
The on-demand GitHub Action `build-rename` of the main repository renames all
artifacts to a namespace of your choice and pushes the result as a
ready-to-install branch:

1. **Fork** the [abap2UI5 repository](https://github.com/abap2UI5/abap2UI5)
2. **Run the Action** — in your fork, open the *Actions* tab (enable workflows
   when asked) and select the **build-rename** workflow. Start it with your new
   name, e.g., `ZMYUI5`: a letter followed by letters, digits or underscores,
   max. 10 characters, without an underscore at the end (the workflow adds it).
   A [registered namespace](#what-renaming-does-not-cover) such as `/CA2UI5/`
   works too. The inputs `with_702` and `with_cloud` are on by default and also
   build the 7.02 and the ABAP Cloud variant; switch off what you do not need
3. **Pull** the branch that fits your system (table below) with abapGit, into a
   package of its own. For ABAP Cloud see [below](#abap-cloud-and-7-02)
4. **Activate** the ICF node in `SICF` (not on ABAP Cloud): `/sap/bc/zmyui5`
   for `ZMYUI5`, `/sap/bc/ca2ui5/ui5` for `/CA2UI5/`. It serves the renamed
   installation; `/sap/bc/z2ui5` stays with the original
5. **Rename the references in your apps** that run on it: `z2ui5_if_app` becomes
   `zmyui5_if_app`, and so on for every `z2ui5_` name. Leave `z2ui5.cc` and
   `z2ui5/model/…` in the views as they are. In a project made from the
   [app-template](/advanced/working_off_stack),
   `node .github/scripts/rename.mjs --name ZMYUI5 --out build/renamed` writes
   the renamed copy of `src/`; it moves your own `zcl_` objects under the new
   name as well (`zmyui5_cl_my_app`)

The workflow pushes up to three branches:

| Branch | For | Contents |
|---|---|---|
| `rename_<name>` (e.g., `rename_zmyui5`) | Standard ABAP from 7.50 | the complete renamed `src` tree with a matching `.abapgit.xml`. The ICF node, its handler and the BSP of `src/03` are renamed with the rest, so the branch is a whole installation |
| `rename_<name>_702` | NetWeaver 7.02 to 7.4x | the same renamed tree, run through the downport that builds the branch `702` and linted with the 7.02 rules before it is pushed. No BSP, as on `702` ([Downporting](/advanced/downporting)) |
| `rename_<name>_cloud` | ABAP Cloud | the tree of the branch `cloud`, renamed: the HTTP service, its inbound service and IAM app follow the name ([ABAP Cloud](#abap-cloud-and-7-02) below) |

**The namespace `/Z2UI5/` is built already.** abap2UI5 and its add-ons run
the same rename with the registered namespace `/Z2UI5/` on every push to
`main`, so you need no fork for it: each repository has the branches
`standard-#z2ui5#` (Standard ABAP), `702-#z2ui5#` (7.02) and
`cloud-#z2ui5#` (ABAP Cloud), as far as it has that variant. abapGit writes
the slashes of a namespace as `#`. `z2ui5_cl_ui5_client` becomes
`/z2ui5/cl_ui5_client` and the ICF node moves to `/sap/bc/z2ui5/ui5`. The
`/Z2UI5/` installation and the original cannot be installed in the same system:
the two share the ICF node `/sap/bc/z2ui5`. The installation, with the
namespace entry and its repair license, is on
[Namespace /Z2UI5/](/configuration/namespace).

**Rename the add-ons with the same name.** An add-on with a `build-rename`
workflow of its own, such as custom-controls, renames every reference to
abap2UI5 along, so its branch `rename_<name>` runs on the abap2UI5 renamed with
that name. The renamed endpoint asks for the community controls under its own
prefix as well: `zmyui5_cl_cci_bundle` in `ZMYUI5`, `/ca2ui5/cl_cci_bundle` in
`/CA2UI5/`.

**The samples rename with the same name, too.** The three sample
repositories - [samples](https://github.com/abap2UI5/samples),
[samples-controls](https://github.com/abap2UI5/samples-controls) and
[samples-stack](https://github.com/abap2UI5/samples-stack) - have the same
`build-rename` workflow: start it in your fork of each with the name you gave
abap2UI5, and its branch `rename_<name>` runs on that renamed installation.
Their `/Z2UI5/` branches are built on every push, like the framework's.
samples and samples-controls are renamed whole. samples-stack leaves out its
RAP, AMC/APC and MIME packages, which cannot be renamed yet; the log of the run
lists them with the reason.

To upgrade an installation later, sync your fork with upstream and re-run the
workflow with the same name. The branches are updated to the current state;
nothing is pushed when there are no content changes. Then pull again with
abapGit.

### ABAP Cloud {#abap-cloud-and-7-02}
The branch `rename_<name>_cloud` is the tree of the branch `cloud` with every
object renamed, the service package included: the handler
`<name>_cl_ui5_icf_handler`, the HTTP service `<NAME>` (for a namespace
`<NAMESPACE>UI5`, e.g. `/Z2UI5/UI5`, since a namespace alone is no object
name), its inbound service `<NAME>_HTTP` (SCO2) and that one's IAM app
`<NAME>_HTTP_IBS` (SIA6). Pull it with abapGit for Eclipse, as on
[ABAP Cloud](/configuration/abap_cloud#installation). Two things of the branch
`cloud` are not in it, and you create them in the system:

| On the branch `cloud` | Object type | Why it is left out |
|---|---|---|
| the SUSH of `Z2UI5` | Authorization default values of the HTTP service | its name is a hash the system derives from the service - it creates the SUSH with the renamed service |
| `Z2UI5_IAM_EXT`, `Z2UI5_BC`, `Z2UI5_BC_0001` (`src/03/02`) | IAM app (SIA6), business catalog (SIA1) and its app assignment (SIA7) for the launchpad | they name that hash and the deployed Fiori app of the original, neither of which exists renamed |

The renamed installation runs as an HTTP service without them. For a tile,
deploy the folder `app` of the branch `cloud`
([S/4 Public Cloud](/configuration/s4_public_cloud#_4-deploy-the-ui5-app-optional))
under a name of your own, and create the IAM app and business catalog for it.
Two things in the folder `app` have to change first, because no branch carries
it renamed:

- the data source in `manifest.json`, which has to point at the renamed HTTP
  service
- the UI5 names `z2ui5`, `z2ui5.…`, `z2ui5/…` and `z2ui5-display` in the
  quotes of its files, which become the
  [UI5 namespace](#the-frontend-namespace) of the installation: the app waits
  for the module `z2ui5/embed`, and the renamed service defines
  `zmyui5/embed`

### What Renaming Does Not Cover
**Names in string literals.** abaplint rewrites object names and every
reference the compiler can see: a `TYPE REF TO`, a static call, an
`INTERFACES`. By default it leaves a string literal as it is. The framework has
no literal that names one of its own objects, and the check
`npm run check:rename` keeps it that way. A dynamic call by class name in your
own code is yours to adapt.

**The names in an app's view.** The `z2ui5.cc` XML namespace and the modules
`z2ui5/model/formatter` and `z2ui5/model/clipboard` stay `z2ui5` in a renamed
installation, and the two sibling roots keep their names — see
[The Frontend Namespace](#the-frontend-namespace) above.

**Real SAP namespaces.** The `build-rename` workflow takes a registered SAP
namespace with both slashes (`/CA2UI5/`), at most 10 characters including them.
`z2ui5_cl_ui5_client` becomes `/ca2ui5/cl_ui5_client`, abapGit stores it as
`#ca2ui5#cl_ui5_client`, and the branch is `rename_ca2ui5`. The workflow does
not create the namespace in your system: set it up there (transaction SE03) and
create a package of that namespace before you pull.

### Renaming in Practice: ajson
abap2UI5 uses the abaplint rename itself. Its JSON handling comes from the
open-source project [ajson](https://github.com/sbcgua/ajson), integrated under
the `z2ui5` namespace via renaming, so abap2UI5 and ajson can be pulled
separately into the same system without collisions. The
[mirror-ajson](https://github.com/abap-util/mirror-ajson) repository holds ajson
renamed to the `zabaputil_` of `abap-util`, and once a month a workflow of the
framework renames what it needs to `z2ui5_cl_ui5_ajs` and opens a pull request
with what changed. abapGit bundles ajson under its own namespace the same way.

### Background
Two articles describe how the rename came about:
- [Automagic standalone renaming of ABAP objects](https://community.sap.com/t5/application-development-blog-posts/automagic-standalone-renaming-of-abap-objects/ba-p/13499851)
- [Renaming of ABAP Artifacts — The Power of abaplint and abapGit in ABAP Development](https://www.linkedin.com/pulse/renaming-abap-artifacts-power-abaplint-github-actions-development-kqede/)
