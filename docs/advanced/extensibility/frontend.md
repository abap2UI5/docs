---
outline: [2, 4]
description: Change the abap2UI5 frontend itself - the two source folders, the setup, a local development server, and the generated ABAP classes to commit before a pull request.
---
# Frontend

How to change the abap2UI5 frontend itself, for a pull request to the framework.
Controls and CSS of your own go into a BSP of your own instead: see
[Custom Controls](/advanced/extensibility/custom_control).

The frontend lives in the framework repository, in two folders:

| Folder | What it is |
|---|---|
| `bundle/webapp` | the frontend itself: the component, the actions, the custom controls, the developer tools. The backend serves it as one script, `?z2ui5-bundle`, and the custom controls as a second one, `?z2ui5-bundle=cc` |
| `app_source/webapp` | the minimal UI5 app that runs abap2UI5: one view with one embed control, which loads the bundle from the backend. The page the node answers a GET with and the BSP `Z2UI5` are written from it |

Nothing under `src/01/03` or `src/03/02` is edited by hand: those are the
generated ABAP copies of the two folders.

## Setup
With Node.js 22 or later:
```sh
git clone https://github.com/abap2UI5/abap2UI5
cd abap2UI5
npm ci
npm --prefix bundle ci
```

## Build & Test
The framework also runs in Node, without an SAP system. Build the transpiled
backend once, then start the development server that answers `?z2ui5-bundle`
from `bundle/webapp` as it is on disk:
```sh
npm run downport && npm run auto_transpile
npm run express:live
```
Open `http://localhost:3000`, edit a file under `bundle/webapp` and reload the
page. The page itself and its app (`app_source/webapp`) come from the built
backend and are not live.

To see a change of `app_source/webapp`, run that folder as the UI5 project it
is: `npm install`, then `npm run start-local` against the server above, or
`npm start` against an SAP system. The system's URL goes into its `ui5.yaml`,
user and password into a `.env` copied from `.env.example`. Either way the
bundle comes from the backend: an SAP system shows a change of `bundle/webapp`
only after the generated classes below are in it.

## Before PR (Optional)
Write the change into the generated ABAP classes and the BSP; CI fails while
they lag behind the sources:
```sh
npm run app2abap
```
It formats the JavaScript and regenerates `src/01/03` and `src/03/02`. Commit
the regenerated files together with the change. A pull request from a fork needs
this step: the comment `/fix app2abap`, which a maintainer can use instead,
works on branches of the repository itself only.
