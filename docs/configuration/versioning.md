---
outline: [2, 4]
description: Release tags and cadence of abap2UI5, what counts as stable API, the legacy objects in abap2UI5-ext, how deprecations are announced, and how to upgrade, stay on a release, roll back and re-test.
---
# Versioning, Upgrade

How to upgrade an installation, pin it, roll it back and re-test it, and which
objects you may build on. What shipped when is on
[Release Notes](/resources/changelog), what has a successor on
[Deprecations](/resources/deprecations).

## Release Tags

A release is three tags with the same number. A tag does not move, a branch
does; what each carries is on
[Deployment Scenarios](/configuration/installation#frontend-branches).

| Tag | On the branch | For |
|---|---|---|
| `X.Y.Z` | `main` | 7.50 and later |
| `X.Y.Z-702` | `702` | below 7.50 |
| `X.Y.Z-cloud`, from 1.153.0 on | `cloud` | ABAP Cloud |

The constant `z2ui5_if_app=>version` holds the installed release. In 1.153.0 it
still says `1.152.0`, in all three tags: look at the tag in abapGit there.

Releases have no fixed interval; the dates are on the
[changelog](/resources/changelog). The framework's security policy supports the
latest release only.

## What Is Stable API

The released API is the package `src/02`, eight objects:

| Object | What it is |
|---|---|
| `z2ui5_if_app` | the interface every app implements - `main( )`, `id_draft`, `id_app`, the `version` constant |
| `z2ui5_if_client` | the client API: binding, events, views, popups, navigation - the [API reference](/resources/api) is generated from it |
| `z2ui5_if_ui5_exit` | the user exit: the page configuration and the per-roundtrip settings |
| `z2ui5_if_ui5_monitor` | the roundtrip monitor - [Monitoring](/configuration/monitoring) |
| `z2ui5_cl_ui5_http_handler` | the handler your ICF handler class calls |
| `z2ui5_cl_ui5_view_builder` | the view builder |
| `z2ui5_cl_ui5_headless` | one roundtrip without HTTP: `request( )` takes the request JSON the frontend sends and answers the response JSON; to test an app, use [headless-frontend](/tutorials/step-12#testing-the-roundtrip) |
| `z2ui5_cl_ui5_test` | the test harness that drives an app from ABAP Unit, one roundtrip per call - **deprecated**, the successor is [headless-frontend](https://github.com/abap2UI5/headless-frontend) ([Deprecations](/resources/deprecations#ui5-test)) |

The changelog marks an incompatible change to this package `BREAKING`.

Everything in `src/00` and `src/01` is internal and may change in any release
without a note. The [linter](/advanced/linter) reports a call into it as
`non-released-api`. From 1.152.0 on no class in `src/01` and `src/02` is
`FINAL`, so you can inherit from them; check a subclass of an internal class on
every upgrade.

## The Legacy Objects

These objects are no longer part of the framework:

- the predecessor view builder
- the superseded types interface
- the retired utility classes
- the built-in popups, whose successor is the
  [ui-toolkit add-on](https://github.com/abap2UI5-addons/ui-toolkit)

If your code still names one of them, install
[abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) next to abap2UI5. It
ships them frozen: they keep their names and are not changed, so an app that
uses them keeps running after an upgrade. They are not API; the replacement for
each is on [Deprecations](/resources/deprecations).

## How Deprecations Are Announced

Three places, in this order:

1. The **changelog** of the release, which is also its GitHub release notes: `!`
   is a change, `-` a removal, and `BREAKING` says that a call stops compiling.
2. The [Deprecations](/resources/deprecations) page: one row per call, with the
   replacement and the release of the change or the removal. Rows marked *next
   release* are on `main` and not in a tag yet.
3. The interface itself: an obsolete method of `z2ui5_if_client` carries
   *obsolete* in its documentation comment and stays callable; the
   [API reference](/resources/api) leaves it out.

There is no fixed period between a deprecation and its removal. Expect removals
in any release: 1.144.1, 1.145.0, 1.149.0, 1.151.0, 1.152.0 and 1.153.0 each
had some.

## How to Upgrade

1. **Read the changelog** of every release between yours and the target, and
   the deprecations page for the rows whose status falls in that range.
2. **Run the linter** over your app packages, in the Git checkout abapGit
   writes them to: `npx @abap2ui5/linter src --fix-dry-run` shows what it
   would change, `--fix` changes it. The linter rewrites the mechanical part
   and reports the rest.
3. **Pull the tag** on the development system: in abapGit, switch the
   repository to the new [tag for your system](#release-tags) and pull. Do not
   pull `main`: it may carry an API no release has yet. A system that uses the
   legacy objects pulls
   [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) in the same step.
   On ABAP Cloud, activate what arrives inactive.
4. **Nothing else to pull for the frontend.** The frontend and the BSP `Z2UI5`
   for the launchpad are part of the same pull. An installation whose BSP
   still comes from the retired abap2UI5/frontend repository switches once:
   [Coming from the frontend repository](/configuration/installation#frontend-branches).
5. **Transport** the framework, node and BSP included, to the next system,
   then your apps - [Transport, Landscape](/configuration/transport).

## The 702 Branch

Below 7.50, pull the tag `X.Y.Z-702`, not the branch `702`: the branch is
generated from `main` and force-pushed on every rebuild
([Downporting](/advanced/downporting)).

## Pinning

Pin two versions:

- **abap2UI5**: in abapGit, link the repository to a tag and leave it there.
- **UI5**: it is not part of the pull, and the default bootstrap URL follows the
  newest release. Set a fixed version in `cs_config-src`
  ([Bootstrapping](/configuration/setup/ui5_bootstrapping)).

## Rollback

Switch the abapGit repository back to the previous tag and pull. Then re-test as
after an upgrade.

- **Objects the older release does not have are deleted**: abapGit lists them as
  deleted in the repository. In a rollback to 1.150.0 or older that includes the
  node `/sap/bc/z2ui5` and the BSP.
- **Drafts of the newer release stay** in `Z2UI5_T_01` until they expire, after
  four hours by default ([Sizing](/configuration/sizing#draft-table-growth)).
  The older release may not be able to load one. The user then sees one error
  page and starts the app again.

## What to Re-Test

After every pull, on the development system and again on the quality system:

- **The start page.** Open the node, enter `z2ui5_cl_ui5_app_hi_world`, press
  **Check** and open the link. That tests handler, node, exit and table.
- **Your ABAP Unit tests** over the app packages, and the linter.
- **Each app once**: start, one event, one navigation, one popup where the app
  has one. A view that names a control or property the newer UI5 does not have
  fails only here.
- **The exit's effect**: the bootstrap source, the hidden error details, the CSP
  and the headers. The Admin Cockpit shows them on one screen
  ([Monitoring](/configuration/monitoring#admin-cockpit)).
- **The launchpad tiles**, if any: the app index of the UI5 repository has
  to know the new content of the BSP - [Fiori Launchpad](/configuration/launchpad#troubleshooting).

When an app behaves differently after the upgrade, read the changelog entries
between the two releases. If the change is not described there, open an issue
with a sample.
