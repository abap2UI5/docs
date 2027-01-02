---
outline: [2, 4]
description: How to contribute to abap2UI5 - code, samples and documentation, turning answers into pages, and where to ask for help.
---
# Contribution

abap2UI5 is an open-source project built by the ABAP community, often in free
time or alongside other projects. All kinds of contributions are welcome.

## How You Can Contribute
Ways to contribute:
- Improve the framework itself — a fix, a frontend action, a test. A UI5
  control or property needs no addition: the view builder writes any of them
  as it is, and the legacy builder with a method per control is frozen
- Build a custom control for your scenario and share it
- Share your demos and apps
- Improve the documentation and its code snippets
- Propose something new, whatever its size

## Where a Change Goes

| Contribution | Repository | Before the pull request |
| --- | --- | --- |
| framework: a fix, a frontend action, a test | [abap2UI5/abap2UI5](https://github.com/abap2UI5/abap2UI5) | `npm ci`, then `npm run verify`; a user-visible change gets a line under `unreleased` in `changelog.txt` |
| this documentation | [abap2UI5/docs](https://github.com/abap2UI5/docs) | `npm ci`, then `npm run check` |
| a sample app | [abap2UI5/samples](https://github.com/abap2UI5/samples) | `npm ci`, then `npm run launchpad` and `npm run check`; the regenerated files go into the commit |
| a custom control to share | [abap2UI5-addons/custom-controls](https://github.com/abap2UI5-addons/custom-controls) | `npm ci`, then `npm run build` and `npm run check`; the regenerated `src/01/` goes into the commit |

The steps are the same everywhere: fork the repository, work on a branch, run
the checks, open a pull request against `main`. Node.js 22 or newer runs the
checks; no SAP system is needed for them. The `CONTRIBUTING.md` of each
repository has the details -
[the framework's](https://github.com/abap2UI5/abap2UI5/blob/main/CONTRIBUTING.md),
[the documentation's](https://github.com/abap2UI5/docs/blob/main/CONTRIBUTING.md).

## Turn Answers into Documentation
When a question comes up on Slack or in an issue for the second time, make the
answer permanent, in one of three places:

- an entry in [Common Failures](/cookbook/troubleshooting/common_failures),
  when the question starts from an error message
- a paragraph on the page that should have answered it
- a check that makes the mistake impossible to merge, when a script can
  decide it

The project works the same way: every defect found by hand becomes a rule, a
reference example or a check, so nobody has to discover it twice.

## Need Help?
For problems or questions, open an [issue](https://github.com/abap2UI5/abap2UI5/issues).
