---
outline: [2, 4]
description: The abap2UI5 linter reconstructs the UI5 view out of the ABAP that builds it and reports what UI5 does not have, without an SAP system - findings, rules, the pipeline, the library.
---
# abap2UI5 linter

[`@abap2ui5/linter`](https://github.com/abap2UI5/linter) checks an app class and
the UI5 view it builds **together**, without an SAP system. Use it while
developing and in your pipeline. It reconstructs the view from the builder chain
and reports what neither the ABAP compiler nor UI5 tooling sees:

- a binding path the model has no field for
- an event argument the control never delivers
- a control that exists in the newest UI5 and not on the release your users are
  on

## Try it in one line

```sh
npx @abap2ui5/linter src
```

It needs Node.js 22 or newer, and no install or configuration. Checked are the
classes that build a view with `z2ui5_cl_ui5_view_builder` and the raw
`*.view.xml` and `*.fragment.xml` files; `--all-classes` adds the classes that
build no view.

```
src/zcl_my_app.clas.abap
  36:14  error  sap.m.Page has no aggregation contentt - typo?                       unknown-aggregation
  40:22  error  sap.m.Button type="Emphasised" is not a valid value (allowed: ...)   invalid-property-value
```

Files with nothing to report are not printed.

::: tip Name the package, not the command
The package installs the command `abap2ui5lint`. Without an install,
`npx abap2ui5lint` looks for a *package* of that name, which is not this one:
write `npx @abap2ui5/linter`. Once it is installed in a project,
`npx abap2ui5lint` works.
:::

To keep it in the project:

```sh
npm install -D @abap2ui5/linter          # pin it for CI and for your machine
npx abap2ui5lint --init                  # write a commented abap2ui5lint.jsonc
npx abap2ui5lint src --watch             # run again on every save
```

For a new app repository, [Working Off-Stack](/advanced/working_off_stack)
walks through **app-template**, which has all of this set up.

## Reading a finding

Every finding carries the position in the ABAP source, a severity, a message and
a rule id:

```
src/zcl_my_app.clas.abap
  20:9   error    a( n = `title` ) without an element to attach it to …            attribute-without-element
  31:18  error    text is set twice on the same control …                          duplicate-property
  44:22  warning  sap.m.GenericTile systemInfo is @since 1.92.0 …                  member-too-new
  51:35  hint     event NO_HANDLER is raised but never handled …                   event-without-handler

4 problems (2 errors, 1 warning, 1 hint)
abap2ui5-linter: 12 files, 1 failing, 0 skipped (target SAPUI5 1.71, metadata from 1.151.0, failing on warning)
```

| Severity | Meaning |
| --- | --- |
| `error` | the app breaks: a dump, a control that will not load, a value UI5 rejects, or a defect that silently destroys the view |
| `warning` | it works where it was written, but not necessarily on the target system (version floor, deprecation) — or the data behind it is not what the author thinks it is |
| `hint` | worth knowing, never wrong by itself |

The config and a source waiver name a rule by its **rule id**. What it means,
with an example before and after the fix, is in the
[rule reference](https://abap2ui5.github.io/linter/), one anchor per id;
`npx abap2ui5lint --explain <rule-id>` prints the same text in the terminal.

`--fail-on error|warning|hint|never` sets the lowest severity that fails the run
(default `warning`; `--advisory` is the same as `--fail-on never`). Every
finding is *reported* regardless.

| Exit code | |
| --- | --- |
| `0` | clean, or nothing at or above `--fail-on` |
| `1` | a finding at or above `--fail-on`, a render error, or a stale [baseline](#adopting-it-on-a-codebase-that-already-exists) entry |
| `2` | the run did not happen: bad usage, a broken config file, or a render gate that was asked for and has no runtime |

## What it checks

Two checks, called *gates*, run over every file, together with the abap2UI5
rules.

### The property gate

Every name in the view is resolved against a **UI5 metadata snapshot**: the
controls OpenUI5 ships, with their members, types and the values of every enum.
It needs no browser and catches:

| | |
| --- | --- |
| a control, property, aggregation or enum value UI5 does not have | `sap.m.Shell2`, `Button typ=`, `Page contentt`, `type="Emphasised"` |
| a name UI5 does not have **yet** on your target release | a member `@since 1.92` on a 1.71 system |
| an icon that is wrong, too new, or gone again | `sap-icon://textFormatting` matches nothing ever (it is `text-formatting`), `information` arrived in 1.80 |
| structural defects in the view | two controls in a 0..1 aggregation, a duplicate `id`, an undeclared namespace prefix, an aggregation inside an aggregation |
| layout that breaks on older releases | a `ToolbarSpacer` inside a `sap.m.Bar` deletes every sibling after it before 1.76 |

Not checked:

- the value of a binding or expression, which is a runtime matter
- custom namespaces
- members of a control whose inheritance chain leaves the snapshot

### The render gate

The view is then loaded with a real `XMLView.create` in headless Chromium
against a local OpenUI5 runtime, with UI5 **future mode** active. It catches a
view that **fails to load at all**: a broken expression binding, a strict
property-type violation, a control that resolves to a 404.

It needs a UI5 runtime, which ships as a second package:

```sh
npm install -D @abap2ui5/linter-render    # the UI5 runtime, once
npx playwright install chromium           # and its browser
```

Without it the run skips this gate with a warning; `--no-render` skips it
silently. In CI write `--render`: a missing runtime then fails the run.

### The abap2UI5 rules

These rules find the defects *between* the ABAP class and the view it builds,
which stay **silent** at runtime. A selection:

| Rule | What it catches |
| --- | --- |
| `unknown-binding-path` | a hand-written `{/TYPO}` the derived model has no path for — the field just stays empty. Inside a bound aggregation a relative `{TYPO}` is resolved against the **row**, so a misspelled column is caught too |
| `frozen-view-builder` | the class builds its view with the frozen predecessor of `z2ui5_cl_ui5_view_builder`, which left the framework in 1.151.0 and compiles only with [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) installed (see [Deprecations](/resources/deprecations)). Its controls, properties and bindings are not checked, and it is not rendered; only the rules that read the class run |
| `removed-api` | a name abap2UI5 removed or moved to another repository — a class, a `client->` method, an event constant, a parameter — with the release and what to write instead, from [Deprecations](/resources/deprecations). A removed name is an error, a moved one a warning |
| `binding-to-nonpublic` | a `PROTECTED`/`PRIVATE` attribute bound — only `PUBLIC` attributes reach the model, so the first roundtrip fails with `BINDING_ERROR` |
| `binding-to-local` | a local variable bound — it does not survive the roundtrip, so the value is lost |
| `unconverted-abap-boolean` | an ABAP boolean written straight into the view: it arrives as `X` or empty, and UI5 reads only `true` as true, so on 1.71 `visible = abap_true` makes the control **hidden** |
| `missing-on-navigated-branch` | a lifecycle dispatcher with no `check_on_navigated( )` branch — the app works standalone and goes blank the first time another app hands control back |
| `view-never-displayed` | a view is built and never handed to the client: an empty page, no error |
| `source-line-too-long` | a source line over 255 characters — the class fails to **import**, and abapGit leaves an empty class stub behind |
| `chain-indentation` | a builder call whose indentation contradicts the tree it builds |

The [rule reference](https://abap2ui5.github.io/linter/) lists all of them, more
than two hundred, on one searchable page.

### What it cannot do, by design

- **Event roundtrips and visual fidelity** need a live run: the
  [MCP server](/advanced/mcp_server)'s `run_app` or the
  [VS Code extension](/advanced/vscode)'s `F9`.
- A **helper method** is followed when it gets the view builder as a parameter
  or returns it. Builder calls the linter cannot place are left out; the render
  gate is then skipped with a notice, and the property gate judges the rest.
- A model field the class fills **in code** (a `LOOP` in `model_init`) is empty
  for the render gate, which sees only literal values.

## Seeing the view without a system

`--screenshot` writes the view as a picture instead of checking it. It needs the
runtime and the browser of [the render gate](#the-render-gate):

```sh
npx abap2ui5lint src/zcl_my_app.clas.abap --screenshot app.png
npx abap2ui5lint src/zcl_my_app.clas.abap --screenshot app.png --screenshot-size 390x844,1280x900
npx abap2ui5lint src/zcl_my_app.clas.abap --screenshot app.png --screenshot-theme sap_horizon_dark
```

The default is 1280x900 in `sap_horizon`.

The picture shows the data the class seeds *literally*, so a table filled by a
`SELECT` is empty. A JSON file next to the source fills it, without a flag:

```
src/zcl_travel_list.clas.abap
src/zcl_travel_list.mock.json     ->  { "MT_ROWS": [ { "NAME": "Berlin - Rome" } ] }
```

It is **merged over** the seeded data, so it only has to name the tables you
want filled. `--screenshot-model <file.json>` does the same with a file from
anywhere.

## Fixing what is mechanical

Some rules carry an exact correction and are rewritten in place:

```sh
npx @abap2ui5/linter src --fix          # or --fix-dry-run to see it first
```

Among them: the superseded calls on [Deprecations](/resources/deprecations)
rewritten to their successors, a missing `$` inserted in an event argument, a
missing `xmlns:` declaration added at the view root.

A correction that would have to **guess**, such as which of two duplicate
attributes survives, is reported, not applied.

## Waiving a rule

Three scopes:

**One line** — a comment in the source, in the comment syntax of the file:

```abap
" abap2ui5lint-disable-next-line unknown-binding-path -- filled in a LOOP
```

`-disable-line` waives the line the comment sits on, `-disable` … `-enable`
waives a block, and naming no rule waives every rule. Everything after `--` is
a reason and is ignored.

**One repository** — the `rules` block of the config file: switch a rule off,
give it a different severity, or exclude files from it.

**One member** — `--allow sap.m.Avatar.displaySize` accepts a control or member
newer than your floor.

To leave out whole folders, such as generated ABAP, list regex patterns under
`ignore` in the config file.

### Adopting it on a codebase that already exists

A **baseline** file records the findings a codebase already has:

```sh
npx abap2ui5lint src --update-baseline     # writes abap2ui5lint-baseline.json
```

Commit that file. Next to the config it is found under that name; name a file
elsewhere in the config (`baseline`) or with `--baseline`. From then on:

- the recorded findings are counted but not listed
- **new** findings fail normally
- an entry whose finding is gone is stale and fails too, so the baseline only
  shrinks
- the keys carry no line numbers, so moving code does not invalidate them

## Which UI5 does it check against?

Two settings decide; both describe **your system**.

`--ui5 <version>` is the UI5 release your system runs (default `1.71`). A
control or member introduced *after* it is a finding, and a deprecation is only
reported once it is *in effect* at that version.

`--distribution sapui5|openui5` says which distribution the system serves.
SAPUI5 ships libraries OpenUI5 does not: `sap.ui.comp` (Smart controls),
`sap.suite.*`, `sap.ushell`, `sap.fe`. A SmartTable works on SAPUI5 and is a
runtime error on OpenUI5. `sapui5-only-control` reports those controls as an
error with `openui5`, as a hint while no distribution is set, and not at all
with `sapui5`.

### Deprecated controls

abap2UI5 passes your XML through unchanged, so a deprecated control still
renders as long as UI5 knows it. Three rules report what is deprecated at the
`--ui5` release, so a 1.71 system gets no finding for a control deprecated in
1.120:

| | |
|---|---|
| `control-deprecated` | the control itself, quoting SAP's own replacement text |
| `member-deprecated` | one property or event of a control that is otherwise fine |
| `deprecated-library` | a library deprecated *whole*: `sap.ui.commons` and `sap.ui.ux3` (1.38), `sap.makit` (1.38), `sap.me` (1.34), the legacy chart classes under `sap.viz.ui5` (1.32) |

To prepare an upgrade, `--deprecated-at 1.136` (config `deprecatedAt`) also
reports, as a hint, what UI5 deprecates after `--ui5` and up to that release.

No other rule judges a control of a deprecated library. Many of their names
(`Button`, `Label`, `Dialog`) exist in `sap.m` too, so look at the namespace of
XML copied from an old tutorial.

SAP's current index is
[ui5.sap.com/#/api/deprecated](https://ui5.sap.com/#/api/deprecated).

### Which abap2UI5?

`--abap2ui5 <release>` (config `abap2ui5`) is the abap2UI5 release your system
runs — the `version` constant of `z2ui5_if_app` there. A name added after it is
an `abap2ui5-api-too-new` error, because the class would not activate: a
`client->` method or `cs_event` constant, a parameter a client method gained, a
static of the view builder (`factory( )`, `component_path( )`) or a parameter a
builder method gained (`a( t = )`). Without the setting the rule stays silent.

Each linter release knows the frontend actions, formatters, companion controls
and released objects of the abap2UI5 release it was built with. For an app on a
newer framework commit, from linter 0.14.0 on (not on npm yet), name that
commit's `.github/shared/linter-manifest.json` with `--abap2ui5-manifest <file>`
(config `abap2ui5Manifest`, relative to the config). It replaces the bundled
lists.

## The configuration file

`npx abap2ui5lint --init` writes a commented `abap2ui5lint.jsonc`. The linter
searches the file upward from the current directory and from each checked path.
A CLI flag wins over the file, the file over the built-in default.

```jsonc [abap2ui5lint.jsonc]
{
  "$schema": "./node_modules/@abap2ui5/linter/data/abap2ui5lint.schema.json",
  "paths": ["src"],          // used when the CLI got no positional paths
  "ui5": "1.71",             // the UI5 floor for the property gate
  "distribution": "sapui5",  // or "openui5"
  "failOn": "warning",       // error | warning | hint | never
  "render": true,            // a missing runtime then fails the run
  "allow": [],               // e.g. ["sap.m.Avatar.displaySize"]
  "baseline": "abap2ui5lint-baseline.json",
  "rules": {
    "missing-accessibility": false,        // off
    "member-deprecated": "hint",           // another severity
    "event-without-handler": {
      "severity": "warning",
      "exclude": ["/test/"]                // file regex, case insensitive
    }
  }
}
```

The `$schema` line gives editors completion and validation. Unknown keys and
unknown rule ids fail the run.

## In your pipeline

The GitHub Action:

```yaml
jobs:
  lint-views:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v4
      - uses: abap2UI5/linter@v0
        with:
          paths: src
          min-ui5: '1.71'
          fail-on: warning
```

- Every input is optional. One you leave out comes from `abap2ui5lint.jsonc`.
- Findings are annotated onto the pull-request diff by default.
- `screenshots: build/screenshots` also **photographs every checked view**,
  whether the check passed or failed.
- The render gate runs by default and downloads a UI5 runtime and Chromium.
  `render: false` skips both and still runs every static rule.
- `@v0` follows the newest `0.x` release. Use a fixed release tag such as
  `@v0.13.2` where a build has to stay reproducible.

Other output formats: `--format markdown` for a job summary, `--format json`
for a tool, `--format sarif` for GitHub code scanning, and `--format checkstyle`
or `junit` for Jenkins, GitLab and Azure DevOps.

### Badges

Two options write a [shields.io](https://shields.io/badges/endpoint-badge)
endpoint file, also on a failing run:

- `--badge <file>`: the result (`230 rules passed`, green/yellow/red)
- `--badge-corpus <file>`: the size of the repository
  (`148 apps · 172 views · 2,176 controls`, blue)

### What a clean run still tells you

A run over more than one file closes with what it **looked at**:

```
sources       148 app classes
views         172 documents reconstructed, nested 11 deep, 7 classes produced none
judged        2,176 controls of 106 types, 548 bindings, 69 icons, 4,164 attributes
read in part  10 sources with 17 values or calls the reconstructor could not read
abap2UI5      1.151.0 or later - check_nav_pending( ) and get_nav_tag( )
gates         properties 148 files, render 172 documents
baselined     476 findings suppressed by abap2ui5lint-baseline.json
```

- **`views`, `judged`**: many classes that `produced none`, or zeroes, can
  mean that your views were not checked.
- **`read in part`** counts values or calls the linter could not read (a method
  result, a value filled at runtime) and therefore did not judge. `--verbose`
  lists each with its line and column.
- **`abap2UI5`** (from linter 0.14.0 on, not on npm yet) is the oldest framework
  release the sources need, with the names that need it; the classes do not
  activate on an older system. `abap2UI5's main - in no release yet` stands for
  a name no release has.

From linter 0.14.0 on (not on npm yet), `--fail-on-unresolved` (config
`failOnUnresolved`) fails the run on what was read in part and on an app class
that opened a builder and produced no view — not under `--advisory`.

## As a library

The package is ESM, ships its types and has no dependencies:

```js
import { checkFiles, checkAbapSource, checkXmlSource } from '@abap2ui5/linter';

const results = await checkFiles(['src/zcl_my_app.clas.abap']);
// -> [{ file, findings: [...], renderErrors, docs, model }]
```

`screenshotFiles` needs the render runtime and returns PNGs as buffers. The
`findings` subpath exposes the rule registry, the severities and messages, and
the directives; the `report` subpath the formatters, the run summary and the
badges.

## Where else it runs

The same gates run in these places, all reading the same `abap2ui5lint.jsonc`:

| | |
| --- | --- |
| the **CLI** and the **GitHub Action** | this page |
| the [VS Code extension](/advanced/vscode) | as diagnostics while you type, with the quick fixes and the baseline |
| the [MCP server](/advanced/mcp_server) | as the `validate_view` tool, so an AI agent can check its own work |
| [app-template](/advanced/working_off_stack) | the CLI and the workflow, already wired up |
