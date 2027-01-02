---
outline: [2, 3]
description: The npm packages around abap2UI5 - what each one is for, which ones depend on each other, and the version rules that keep them compatible.
---
# npm Packages

abap2UI5 itself needs no npm. The packages below are the tooling around it and
the ways to run it outside an SAP system: what each one is for, and which
versions go together. The command-line tools, the Node runtime and the CAP
packages need Node.js 22 or later.

## The packages

| Package | What it is | Source |
|---|---|---|
| [`@abap2ui5/linter`](https://www.npmjs.com/package/@abap2ui5/linter) | checks an app class and the view it builds, without a system | [abap2UI5/linter](https://github.com/abap2UI5/linter) |
| [`@abap2ui5/linter-render`](https://www.npmjs.com/package/@abap2ui5/linter-render) | the UI5 runtime the linter's render gate uses | [abap2UI5/linter](https://github.com/abap2UI5/linter) |
| [`@abap2ui5/mcp-server`](https://www.npmjs.com/package/@abap2ui5/mcp-server) | the development loop for AI agents | [abap2UI5/mcp-server](https://github.com/abap2UI5/mcp-server) |
| [`@abap2ui5/node-runtime`](https://www.npmjs.com/package/@abap2ui5/node-runtime) | the framework transpiled to JavaScript, with an HTTP handler | [abap2UI5/abap2UI5](https://github.com/abap2UI5/abap2UI5) |
| [`create-abap2ui5-app`](https://www.npmjs.com/package/create-abap2ui5-app) | a new app project from the [app-template](/advanced/working_off_stack) | [abap2UI5/app-template](https://github.com/abap2UI5/app-template) |
| [`@abap2ui5/bsp`](https://www.npmjs.com/package/@abap2ui5/bsp) | a UI5 app as an abapGit BSP, and back | [abap2UI5/abap2UI5](https://github.com/abap2UI5/abap2UI5/tree/main/tools/bsp) |
| [`@abap2ui5/embed-control`](https://www.npmjs.com/package/@abap2ui5/embed-control) | a UI5 control that runs an abap2UI5 app inside another UI5 app | [abap2UI5-addons/embed-ui5-control](https://github.com/abap2UI5-addons/embed-ui5-control) |
| [`@cap2ui5/cds-plugin`](https://www.npmjs.com/package/@cap2ui5/cds-plugin) | abap2UI5 in a CAP project, apps as JavaScript classes | [cap2UI5/cap2UI5](https://github.com/cap2UI5/cap2UI5) |
| [`@cap2ui5/samples`](https://www.npmjs.com/package/@cap2ui5/samples) | the samples as apps for the CAP plugin | [cap2UI5/samples](https://github.com/cap2UI5/samples) |
| [`@cap2ui5/abap2js`](https://www.npmjs.com/package/@cap2ui5/abap2js) | translates an app class from ABAP into a JavaScript class for the CAP plugin | [cap2UI5/cap2UI5](https://github.com/cap2UI5/cap2UI5) |
| [`@cap2ui5/agent`](https://www.npmjs.com/package/@cap2ui5/agent) | the [agent endpoint](/advanced/agents) of a CAP server, added to the plugin | [cap2UI5/cap2UI5](https://github.com/cap2UI5/cap2UI5) |

The [VS Code extension](/advanced/vscode) is not on npm but on the
Marketplace. It bundles the linter and starts the MCP server.

## How they depend on each other

| Package | Relation |
|---|---|
| `@abap2ui5/linter` | `@abap2ui5/linter-render` is its optional peer; the VS Code extension reads it |
| `@abap2ui5/mcp-server` | has the linter as a peer, in a range of minors |
| `@cap2ui5/cds-plugin` | pins `@abap2ui5/node-runtime` exactly; `@cap2ui5/samples`, `abap2js` and `agent` have the plugin as a peer |
| `@abap2ui5/embed-control` | talks HTTP to abap2UI5 on ABAP, to node-runtime or to the CAP plugin |
| `@abap2ui5/bsp` | depends on nothing; abap2UI5 writes its BSP `Z2UI5` with it, the embed control's CI the BSP of its examples |

## Which versions go together

- **node-runtime and the framework.** The version of
  `@abap2ui5/node-runtime` is the framework's version, and it is built from
  that release's tag. npm can be a release behind the framework. Its
  `@abaplint/runtime` is pinned to the version the
  transpile ran with, because transpiled code is tied to its runtime.
- **The BSP tool shares that version.** `@abap2ui5/bsp` is published from the
  same release tag. Nothing pins it.
- **The CAP plugin pins one node-runtime.** `@cap2ui5/cds-plugin` depends on
  exactly one `@abap2ui5/node-runtime` version, the one its tests ran
  against. A project that wants another one says so with npm `overrides`;
  the log line at startup names the version that was loaded.
- **The other CAP packages follow the plugin's minor.** While the plugin is
  `0.x`, a minor release may change how apps are written. The peer range of
  `@cap2ui5/samples` therefore lists the plugin minors it runs on.
  `@cap2ui5/abap2js` and `@cap2ui5/agent` carry the plugin's version and accept
  that minor only.
- **The linter and its render runtime share a minor.** Both are released
  together under one version number. `@abap2ui5/linter` accepts
  `@abap2ui5/linter-render` from a fixed floor up to its own minor;
  `npm view @abap2ui5/linter peerDependencies` prints the range. The render
  runtime pins the OpenUI5 version the linter's metadata was generated from.
  Its old name, `@abap2ui5/render-runtime`, is deprecated.
- **The embed control needs abap2UI5 1.145.0 or later** on the server, on ABAP
  as well as through node-runtime or the CAP plugin. It needs 1.146.0 or later
  wherever the page it sits in routes by the URL hash, such as a
  [Fiori elements object page](/advanced/fiori). Its README lists what 1.145.0
  does not do yet.
- **The MCP server accepts a range of linter minors.** It declares
  `@abap2ui5/linter` and `@abap2ui5/linter-render` as peers;
  `npm view @abap2ui5/mcp-server peerDependencies` prints the range. npm
  installs the linter with the server, the render runtime only on request. When
  the project has a linter outside that range, `npm install` of the server stops
  with `ERESOLVE`.
- **The MCP server picks the framework release** the project's
  `abaplint.jsonc` pins, else the newest on npm.

## Starting the command-line tools

A command has a different name than its package. Name the scoped package, or
pass `--no-install`, so that `npx` cannot fetch an unrelated package that
carries the command's name:

| Tool | Without an install | Installed in the project |
|---|---|---|
| New project | `npm create abap2ui5-app@latest my-app -- --class zcl_my_app` | - |
| Linter | `npx @abap2ui5/linter src` | `npx --no-install abap2ui5lint src` |
| MCP server | `npx -y -p @abap2ui5/mcp-server abap2ui5-mcp` | `npx --no-install abap2ui5-mcp` |
| ABAP Unit runner | `npx -y -p @abap2ui5/mcp-server abap2ui5-unit` | `npx --no-install abap2ui5-unit` |
| Flow replay | `npx -y -p @abap2ui5/mcp-server abap2ui5-flow src` | `npx --no-install abap2ui5-flow src` |
| BSP tool | `npx @abap2ui5/bsp app2bsp webapp --name ZMYAPP` | `npx --no-install abap2ui5-bsp app2bsp webapp --name ZMYAPP` |
| Transpiler for your own apps | `npx -y -p @abap2ui5/node-runtime abap2ui5-transpile abap abap2ui5` | `npx --no-install abap2ui5-transpile abap abap2ui5` |
| cap2UI5 translator | `npx -y -p @cap2ui5/abap2js cap2ui5 abap2js src` | `npx --no-install cap2ui5 abap2js src` |

`abap2ui5-transpile` transpiles the framework and the classes in `abap/`
together into a runtime in `abap2ui5/`; a host imports `serve` from
`./abap2ui5/host.mjs` instead of from the package. With `--unit-tests` it also
writes the ABAP Unit runner for your test classes, started with
`node abap2ui5/index.mjs`. Before 1.148.0 the command is `abap2ui5-own-apps`,
now deprecated; the
[README of the package](https://www.npmjs.com/package/@abap2ui5/node-runtime)
has both in full.

`serve( )` listens on `127.0.0.1` unless you pass a `host`; up to 1.151.0 it
listened on every interface. It answers requests addressed to a loopback name
or to that `host`, and refuses any other with a 403 unless `allowedHosts` names
it. A container that is reached from outside needs `host: "*"` and its name in
`allowedHosts`.

`abap2ui5-flow` deploys the folder, builds the backend and replays the flows
recorded in `flows/`; the `flow_record` tool of the
[MCP server](/advanced/mcp_server#the-tools) writes them.

The translator takes a class file or a folder and writes the modules to
`srv/apps`, or to the folder `--out` names. A CAP project adds it with
`npm add -D @cap2ui5/abap2js`.

The BSP tool has three commands:

- `app2bsp` writes an app folder as the abapGit repository of a BSP.
- `bsp2app` turns a serialized BSP back into an app folder.
- `check` holds a BSP to the page rules: names the system accepts, no line over
  255 characters.

`app2bsp` refuses an app that breaks these rules. The common cases are
`Component-preload.js` and the output of the `minify` task. The
[README](https://github.com/abap2UI5/abap2UI5/tree/main/tools/bsp#readme) has
the options and the build that leaves both out.
