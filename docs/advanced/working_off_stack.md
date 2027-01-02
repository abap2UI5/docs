---
outline: [2, 4]
description: An abap2UI5 app as a git repository that abapGit pulls into the system - the app-template, the checks that run before the class reaches a system, and the loop a developer works in off-stack.
---
# Working Off-Stack

A class typed straight into a system is not versioned and not reviewed. The
typical mistakes of an abap2UI5 app are invisible to the ABAP compiler and show
up as a blank screen: a control that does not exist on the release your users
are on, or a binding pointing at nothing.

Working off-stack keeps the class in a git repository that abapGit pulls into
the system, with the checks running before it gets there.
[**abap2UI5/app-template**](https://github.com/abap2UI5/app-template) is that
repository, already assembled.

## What it gives you

| | |
| --- | --- |
| `src/zcl_app_001` | a working app — an input, a bound table, an event — in the canonical shape its `AGENTS.md` describes |
| `abaplint.jsonc` | ABAP syntax and style, with the framework resolved as a dependency, so it compiles the app **without an SAP system** |
| `abap2ui5lint.jsonc` | the [abap2UI5 linter](/advanced/linter) — the view your ABAP builds, judged against the UI5 API and against your own class |
| `src/zcl_app_001.clas.testclasses.abap` | an ABAP Unit test for that app, with a test double for `z2ui5_if_client` |
| `.github/workflows/check.yml` | both checks and the unit tests, on every pull request and every push to `main` |
| `AGENTS.md` | the conventions an AI assistant should follow in this project and the essentials of the app-building guide, plus a `.claude/settings.json` allowlist so it can run the checks without asking |
| `.claude/skills/` | four skills an agent loads on demand; the full app-building guide is one file among them, `build-an-app/references/building-apps.md` |

## From template to first green check

You need git and Node.js 22 or newer. Press **Use this template** on GitHub,
then:

```sh
git clone <your new repository>
cd <your new repository>
npm ci
npx playwright install chromium   # once: the check loads every view in a browser
npm run check
```

The check needs no SAP system. More commands:

```sh
npm run check:abap2ui5:fast   # the linter without the browser — seconds
npm run watch                 # the same, again on every save
npm run fix                   # apply the corrections the linter can make itself
npm run test:unit             # the ABAP Unit tests, without a system
npm run doctor                # when a check does not start: what is missing
```

An app that calls a class of an [add-on](/resources/addons) needs one more
step, because abaplint resolves the framework alone and reports the add-on's
class as not found:

```sh
npm run add-addon -- ui-toolkit   # registers the add-on in abaplint.jsonc
npm run doctor                    # names the add-on when a check fails that way
```

The name is the add-on's repository name; `npm run add-addon -- --list` prints
the ones the script knows. `add-addon` also registers the add-ons the named one
depends on. On the system an add-on stays an abapGit installation of its own.

## Make it yours

Fresh from the template the repository is called *app-template*, the ABAP
package says *abap2UI5 app*, and the app is `ZCL_APP_001`. One command changes
all three:

```sh
node scripts/rename.mjs --class zcl_my_app --package "My App" --repo my-app
```

Add `--dry` first to see what it would touch. It renames the class in the ABAP
**and** the `CLSNAME` in its `.clas.xml` metadata file — changing only one gives
you an object abapGit imports under one name and ABAP activates under another.

It leaves two things to you:

- the **namespace**: `abaplint.jsonc` requires `^ZCL_` or `^ZCX_` for a class
  and `^ZIF_` for an interface. Change `object_naming` there first if you
  develop behind a company prefix or in a registered namespace.
- the **LICENSE**, which still names abap2UI5 as the copyright holder.

## Then into the system

Commit and push, then install the [framework](/get_started/quickstart) and
your own repository, both with [abapGit](https://abapgit.org). Open
`<your endpoint>?app_start=zcl_my_app`; the endpoint is the one the Quickstart
activates, `/sap/bc/z2ui5` on Standard ABAP.

- The starter app needs framework **1.143.0** or newer. The checks lint against
  the release `abaplint.jsonc` names as `branch`: set it to the release your
  system runs, so a method your system does not have yet is reported. Change the
  number in `.github/abaplint/abap_702.jsonc` and `AGENTS.md` with it.
- A system below ABAP 7.50 needs your app downported:
  [Downporting](/advanced/downporting#your-own-apps).

## Next Steps

- [Tooling](/advanced/tooling) — the editor and agent side of the same loop
- [abap2UI5 linter](/advanced/linter) — what the view check checks, and how
  to adopt it on an existing codebase
