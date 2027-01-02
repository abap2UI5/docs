---
outline: [2, 4]
description: The abap2UI5 linter reconstructs the UI5 view out of the ABAP that builds it and reports what UI5 does not have, without an SAP system - findings, rules, the pipeline, the library.
---
# abap2UI5 linter

An abap2UI5 view is built by a chain of `z2ui5_cl_ui5_view_builder` calls and
handed to the browser as a string. The ABAP compiler never sees a control name,
and UI5 tooling never sees the class. Neither catches:

- a binding path the model has no field for
- an event argument the control never delivers
- a control that exists in the newest UI5 and not on the release your users are
  on

The class activates and the screen comes up empty.

[`@abap2ui5/linter`](https://github.com/abap2UI5/linter) reconstructs the view
from the builder chain and judges the class and the view **together**, with no
SAP system, no deployment and no UI5 project.

## Try it in one line

```sh
npx @abap2ui5/linter src
```

It needs no install, no configuration and no system. The package is about
750 kB and has no dependencies.

```
src/zcl_my_app.clas.abap
  36:14  error  sap.m.Page has no aggregation contentt - typo?                       unknown-aggregation
  40:22  error  sap.m.Button type="Emphasised" is not a valid value (allowed: ...)   invalid-property-value
```

Files with nothing to report are not printed.

::: tip Name the package, not the command
The executable the package installs is called `abap2ui5lint`, as are the
config file, the baseline and the source waivers. But `npx abap2ui5lint` looks
for a *package* of that name, which is not this one. With `npx`, write
`@abap2ui5/linter`; once it is installed in a project, `npx abap2ui5lint` is
the command.
:::

To keep it in the project:

```sh
npm install -D @abap2ui5/linter          # pin it for CI and for your machine
npx abap2ui5lint --init                  # write a commented abap2ui5lint.jsonc
```

For a new app repository, [Working Off-Stack](/advanced/working_off_stack)
walks through **app-template**, which has all of this set up.

## Reading a finding

Every finding carries a position, a severity, a message and a rule id:

```
src/zcl_my_app.clas.abap
  20:9   error    a( n = `title` ) without an element to attach it to …            attribute-without-element
  31:18  error    text is set twice on the same control …                          duplicate-property
  44:22  warning  sap.m.GenericTile systemInfo is @since 1.92.0 …                  member-too-new
  51:35  hint     event NO_HANDLER is raised but never handled …                   event-without-handler

4 problems (2 errors, 1 warning, 1 hint)
abap2ui5-linter: 12 files, 1 failing, 0 skipped (target SAPUI5 1.71, metadata from 1.151.0, failing on warning)
```

**Line and column** point into the ABAP source, not into the generated view.
**The severity** is one of:

| Severity | Meaning |
| --- | --- |
| `error` | the app breaks: a dump, a control that will not load, a value UI5 rejects, or a defect that silently destroys the view |
| `warning` | it works where it was written, but not necessarily on the target system (version floor, deprecation) — or the data behind it is not what the author thinks it is |
| `hint` | worth knowing, never wrong by itself |

**The rule id** at the end of the line is what the config names to change a
rule or switch it off, and what a source waiver names. It is also the anchor of
the rule in the full reference at
[abap2ui5.github.io/linter](https://abap2ui5.github.io/linter/), which says
what the rule means and why it exists, shows the offending source next to the
same source fixed, and links the module in the linter that decides it. Every
report links there: the terminal output ends in a reference block that names
each rule it reported, a job summary links each row, and a GitHub annotation
ends in its rule id and a link to the before/after pair.

`--fail-on error|warning|hint|never` sets which severities fail the run
(default `warning`; `--advisory` is the same as `--fail-on never`). Every
finding is *reported* regardless.

| Exit code | |
| --- | --- |
| `0` | clean, or nothing above `--fail-on` |
| `1` | a finding at or above `--fail-on`, or a render error |
| `2` | the run did not happen: bad usage, a broken config file, or a render gate that was asked for and has no runtime |

## What it checks

Two checks run over every file. The linter calls each of them a *gate*: a
check that has to pass.

### The property gate

Everything the view writes is resolved against a **UI5 metadata snapshot**:
every control OpenUI5 ships, with its full member list and types, and every
enum, generated from the OpenUI5 sources. It needs no browser and catches the
*this name does not exist* defects:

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

Without it the property gate still runs in full, and says so
(`--no-render` asks for that explicitly). In CI write `--render`: a missing
runtime is then an error instead of a silent fallback.

### The abap2UI5 rules

These rules find the defects *between* the ABAP class and the view it builds,
which stay **silent** at runtime. A selection:

| Rule | What it catches |
| --- | --- |
| `unknown-binding-path` | a hand-written `{/TYPO}` the derived model has no path for — the field just stays empty. Inside a bound aggregation a relative `{TYPO}` is resolved against the **row**, so a misspelled column is caught too |
| `frozen-view-builder` | the class builds its view with the frozen predecessor of `z2ui5_cl_ui5_view_builder`, which left the framework in 1.151.0 and compiles only with [abap2UI5-ext](https://github.com/abap2UI5/abap2UI5-ext) installed (see [Deprecations](/resources/deprecations)). No view rule can read it: the rules that read the class itself still run, the ones that judge controls, properties, bindings and the render do not. Only `z2ui5_cl_ui5_view_builder` gets the whole gate |
| `removed-api` | a name abap2UI5 removed or moved to another repository — a class, a `client->` method, an event constant, a parameter. The compiler says only that the name is not found; this finding names the release and what to write instead, from the table on [Deprecations](/resources/deprecations). A removed name is an error, a moved one a warning |
| `binding-to-nonpublic` | a `PROTECTED`/`PRIVATE` attribute bound — only `PUBLIC` attributes are serialized into the model, so the first roundtrip fails with `BINDING_ERROR` |
| `binding-to-local` | a local variable bound — the instance is serialized across the roundtrip, the method stack is not, so the value is lost |
| `unconverted-abap-boolean` | an ABAP boolean written straight into the view: it arrives as `X` or as an empty string, and UI5 reads a boolean attribute as true only when it says `true`, so on 1.71 `visible = abap_true` makes the control **hidden** |
| `missing-on-navigated-branch` | a lifecycle dispatcher with no `check_on_navigated( )` branch — the app works standalone and goes blank the first time another app hands control back |
| `view-never-displayed` | a view is built and never handed to the client: an empty page, no error |
| `source-line-too-long` | a source line over 255 characters — the class does not fail to lint, it fails to **import**, and abapGit leaves an empty class stub behind |
| `chain-indentation` | a builder call whose indentation contradicts the tree it builds. Nothing else in the toolchain formats the chain |

There are more than two hundred rules. The
[rule reference](https://abap2ui5.github.io/linter/) lists each with the reason
it exists and a before/after pair: one searchable page, one anchor per rule id
and one per pair (`#<rule-id>-example`).

### What it cannot do, by design

- **Event roundtrips and visual fidelity** need a live run: the
  [MCP server](/advanced/mcp_server)'s `run_app` or the
  [VS Code extension](/advanced/vscode)'s `F9`.
- A class that builds view parts in helper methods **without the handle idiom**
  cannot be statically reconstructed. The render gate is then skipped with a
  notice; the property gate still runs on what was reconstructed.
- A model field the class fills **in code** (a `LOOP` in `model_init`) has no
  static value, so the render gate only sees what a literal seed sets.

## Seeing the view without a system

`--screenshot` keeps the view the render gate loaded and photographs it:

```sh
abap2ui5lint zcl_my_app.clas.abap --screenshot app.png
abap2ui5lint zcl_my_app.clas.abap --screenshot app.png --screenshot-size 390x844,1280x900
abap2ui5lint zcl_my_app.clas.abap --screenshot app.png --screenshot-theme sap_horizon_dark
```

The view is reconstructed from the builder calls, seeded with a model derived
from the class's own `TYPES`/`DATA`, and rendered against the local OpenUI5
runtime in the theme and viewport you name. Several viewports render in **one**
browser session, so a phone-and-desktop matrix costs little more than one
picture.

**The empty-table problem.** The model is derived from what the class seeds
*literally*. A table filled by a `SELECT` is therefore empty, and a list view
photographs as *No data*. A JSON file next to the source is picked up as
preview data, by convention and without a flag:

```
src/zcl_travel_list.clas.abap
src/zcl_travel_list.mock.json     ->  { "MT_ROWS": [ { "NAME": "Berlin - Rome" } ] }
```

It is **merged over** the derived model and does not replace it, so the file
only has to name the table you want filled. `--screenshot-model <file.json>`
does the same with a file from anywhere.

This is not a preview of the *app*: nothing round-trips, no event reaches ABAP,
and the data is a mock model, not what a system would serve.

## Fixing what is mechanical

Some rules carry an exact correction and are rewritten in place:

```sh
npx @abap2ui5/linter src --fix          # or --fix-dry-run to see it first
```

Among them: the superseded calls on [Deprecations](/resources/deprecations)
rewritten to their successors, a missing `$` inserted in an event argument, a
missing `xmlns:` declaration added at the view root.

Nothing else is touched. A correction that would have to **guess** (which of
two duplicate attributes survives, what event a `_bind` on an event slot meant
to raise) is reported, not applied.

## Waiving a rule

Three scopes, from narrow to wide.

**One line** — a comment in the source, carried by whatever comment syntax the
file has:

```abap
" abap2ui5lint-disable-next-line unknown-binding-path -- filled in a LOOP
```

`-disable-line` waives the line the comment sits on, `-disable` … `-enable`
waives a block, and naming no rule waives every rule. Everything after `--` is
a reason and is ignored.

**One repository** — the `rules` block of the config file: switch a rule off,
give it a different severity, or exclude files from it.

**One member** — `--allow sap.m.Avatar.displaySize` keeps using a control or
member newer than your floor, without touching the rule itself.

### Adopting it on a codebase that already exists

The **baseline** freezes the findings an existing codebase already has:

```sh
npx abap2ui5lint src --update-baseline     # writes abap2ui5lint-baseline.json
```

Commit that file. Next to the config it is read under that name without
being named; a file elsewhere is named in the config (`baseline`) or with
`--baseline`. From then on:

- the frozen findings are counted but not listed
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

abap2UI5 keeps no list of deprecated controls. The framework passes your XML
through unchanged, so **every** control UI5 still knows renders, including the
ones SAP has deprecated. Whether one is reported depends on `--ui5`.

| | |
|---|---|
| `control-deprecated` | the control itself, quoting SAP's own replacement text |
| `member-deprecated` | one property or event of a control that is otherwise fine |
| `deprecated-library` | a library deprecated *whole*: `sap.ui.commons` and `sap.ui.ux3` (1.38), `sap.makit` (1.38), `sap.me` (1.34), the legacy chart classes under `sap.viz.ui5` (1.32) |

All three are held against `--ui5`: a control deprecated in 1.120 is not
reported for a 1.71 system. A deprecated library is absent from the metadata
the other rules read, so only `deprecated-library` reports a `<c:Button>` out
of `sap.ui.commons`. Half of that library's control names (`Button`, `Label`,
`Dialog`, `Panel`, `ComboBox`) exist in `sap.m` too, so XML copied from an old
tutorial brings the deprecated namespace along and still renders something.

For anything the snapshot cannot know yet,
[ui5.sap.com/#/api/deprecated](https://ui5.sap.com/#/api/deprecated) is SAP's
current index.

### Which abap2UI5?

`--abap2ui5 <release>` (config `abap2ui5`) is the abap2UI5 release your system
runs — the `version` constant of `z2ui5_if_app` there. A name added after it is
an `abap2ui5-api-too-new` error, because the class would not activate: a
`client->` method or `cs_event` constant, a parameter a client method gained, a
static of the view builder (`factory( )`, `component_path( )`) or a parameter a
builder method gained (`a( t = )`). Without the setting the rule stays silent,
and the summary's `abap2UI5` row still names the release the sources need.

The closed sets the wire rules judge against — frontend actions, formatters,
companion controls and their events, released objects — are abap2UI5's own,
from the manifest the framework generates, and each linter release bundles a
copy. An app on a framework commit newer than that copy names the framework's
manifest with `--abap2ui5-manifest <file>` (config `abap2ui5Manifest`, relative
to the config). Its sets replace the bundled ones for that run, so a name it
dropped is unknown too, and a file of another format fails the run.

## The configuration file

The config file pins the settings in the repository, like `abaplint.jsonc`.
`abap2ui5lint --init` writes a commented starter version; discovery is
eslint-style, and precedence is CLI flag > config file > built-in default.

```jsonc [abap2ui5lint.jsonc]
{
  "$schema": "./node_modules/@abap2ui5/linter/data/abap2ui5lint.schema.json",
  "paths": ["src"],          // used when the CLI got no positional paths
  "ui5": "1.71",             // the UI5 floor for the property gate
  "distribution": "sapui5",  // or "openui5"
  "failOn": "warning",       // error | warning | hint | never
  "render": true,            // true is a PROMISE: a missing runtime fails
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

The `$schema` line gives editors completion and validation for every key and
every rule id; the schema is generated from the rule registry. Unknown keys and
unknown rule ids fail the run, which catches typos.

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

- Findings are annotated onto the pull-request diff by default.
- `screenshots: build/screenshots` also **photographs every checked view**.
  That step runs whether the check passed or failed.
- The render gate runs by default, which costs the job a UI5 runtime and a
  Chromium download. `render: false` skips both and still runs every static
  rule.
- `@v0` is a moving tag that follows the newest `0.x` release. Use a fixed
  release tag such as `@v0.13.2` where a build has to stay reproducible.

Other output formats: `--format markdown` for a job summary, `--format json`
for a tool, and `--format sarif` for GitHub code scanning, which puts findings
in the Security tab and as native PR annotations.

### Badges

A run can write two [shields.io](https://shields.io/badges/endpoint-badge)
endpoint files: `--badge-corpus` says what the repository **is**
(`148 apps · 172 views · 2,176 controls`, blue), and `--badge` says what the
gate **said** (`124 rules passed`, green/yellow/red). Both are written on every
run, the failing one included.

### What a clean run still tells you

"No findings" does not say whether views were judged or the reconstruction
produced empty ones. So a run over more than one file closes with what it
**looked at**:

```
sources       148 app classes
views         172 documents reconstructed, nested 11 deep, 7 classes produced none
judged        2,176 controls of 106 types, 548 bindings, 69 icons, 4,164 attributes
read in part  10 sources with 17 values or calls the reconstructor could not read
abap2UI5      1.151.0 or later - check_nav_pending( ) and get_nav_tag( )
gates         properties 148 files, render 172 documents
baselined     476 findings suppressed by abap2ui5lint-baseline.json
```

`7 classes produced none` and a `judged` line of zeroes say the gate is not
seeing your corpus. `read in part` counts values or calls the linter could not
read (a method result, a value filled at runtime); they are missing from the
view every rule judged. `--verbose` lists each with its line and column,
`--format json` and SARIF carry them as notes, not findings, and
`--fail-on-unresolved` (config `failOnUnresolved`) fails the run on them and on
an app class that opened a builder and produced no view — not under
`--advisory`.

The `abap2UI5` row is the oldest framework release the sources need: the newest
release among the dated names they use, with the names that need exactly that
one, or `abap2UI5's main - in no release yet` for a name no release has. A class
that calls such a name does not activate on an older system. `--format json`
carries it as `stats.abap2ui5`.

## As a library

The package is ESM, ships `types.d.ts` and has no dependencies:

```js
import { checkFiles, checkAbapSource, checkXmlSource } from '@abap2ui5/linter';

const results = await checkFiles(['src/zcl_my_app.clas.abap']);
// -> [{ file, findings: [...], renderErrors, docs, model }]
```

`screenshotFiles` uses the same runtime and returns PNGs as buffers, so it
works on an unsaved editor buffer. The `findings` subpath exposes the rule
registry, the severity/message annotation and the directive handling; the
`report` subpath holds the formatters, the run summary and the badge builders.

## Where else it runs

The same gates run in four places, all reading the same `abap2ui5lint.jsonc`:

| | |
| --- | --- |
| the **CLI** and the **GitHub Action** | this page |
| the [VS Code extension](/advanced/vscode) | as diagnostics while you type, with the quick fixes and the baseline |
| the [MCP server](/advanced/mcp_server) | as the `validate_view` tool, so an AI agent can check its own work |
| [app-template](/advanced/working_off_stack) | the CLI and the workflow, already wired up |
