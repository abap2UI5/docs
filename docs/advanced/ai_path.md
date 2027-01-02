---
outline: [2, 4]
description: The recommended way to set up an AI assistant for abap2UI5 development in three steps - one plugin, one check command, one browser. With what each step gives you and costs, and a map of where every other tool stands.
---
# AI Setup: The Recommended Path

Three steps set up an AI assistant that writes abap2UI5 apps, checks them and
looks at the result. You can stop after any step. None needs an SAP system; all
three need Node.js 22 or newer with npm.

To try what an assistant can do without installing anything, open the
[AI Studio](https://abap2ui5.github.io/browser-playground/ai/) in the browser.

## The Three Steps

### Step 1: Give the Assistant the Knowledge and the Tools

Run the install for your assistant. The commands, and a question that
shows whether the install worked, are on
[Developing with AI](/get_started/ai#in-your-assistant). What each install
brings:

| You use | You install | It brings |
|---|---|---|
| Claude Code | the plugin | the skills, which explain how an app is built, and the [MCP server](/advanced/mcp_server), whose tools check and run it |
| GitHub Copilot | the Copilot plugin, from the Copilot CLI | the same |
| VS Code | the [extension](/advanced/vscode) | the MCP server, for every assistant in the window |
| another MCP client | [the MCP server alone](/advanced/mcp_server#registering-it-with-your-client) | the tools |
| an agent that reads the open Agent Skills format | the skills, with `npx skills add` | the skills; register the MCP server as well |

**A project with its own `.mcp.json`** brings the server along, and one made
from the [app template](https://github.com/abap2UI5/app-template) has that file:

- On your computer, Claude Code asks whether you trust the folder, then once
  more for the server. This setting in `.claude/settings.json`, which the
  template also has, answers the second question in advance:

  ```json
  {
    "enabledMcpjsonServers": ["abap2ui5"]
  }
  ```

- A cloud session on claude.ai starts the server from `.mcp.json` by itself.
- With the plugin installed as well, Claude Code sees every tool twice. Disable
  the plugin in that project (`/plugin`); the template has the skills too.

### Step 2: Let It Check Its Own Work

Keep your apps in a repository made from the
[app-template](/advanced/working_off_stack). To add the same files to a
project you already have, run this in its folder; it overwrites nothing:

```sh
npm create abap2ui5-app@latest -- --agent-setup
```

Install the checks once. The linter loads every view in the browser and stops
without one. In a project that has no `package-lock.json` yet, run
`npm install` instead of `npm ci`:

```sh
npm ci
npx playwright install chromium
```

One command then checks every class. The template's `.claude/settings.json`
allows Claude Code to run it without asking:

```sh
npm run check
```

It runs two checks: abaplint says whether the ABAP compiles, and the
[abap2UI5 linter](/advanced/linter) says whether the view names controls and
properties that UI5 has.

What you should see: the command ends without findings. The template's
`AGENTS.md` tells the assistant to run it before every commit.

### Step 3: Let It See the Running App

This step is optional. Install a browser for the MCP server:

```sh
npx playwright install chromium
```

Then ask the assistant to run the app. It starts the app on your machine and
looks at a screenshot of it. The first start builds the backend once, which
takes up to a minute.

## What You Get and What It Costs

| Step | You get | It costs |
|---|---|---|
| 1 | an assistant that knows the current API, finds a sample before it writes code, and checks a view in seconds | one or two commands, about 47 MB on the first start |
| 2 | every class compiled and every view checked, on your machine and on every push | a repository made from the template, and `npm ci` and a browser download once |
| 3 | a screenshot of the running app, and tools to fill fields and press buttons in it | a browser download, and about a minute for the first build |

## The Tool Map

![The AI tools on two axes - who acts, you or the AI, and whether an SAP system is needed; the recommended path is the Claude Code or Copilot plugin and the MCP server as step 1 and the linter as step 2](/advanced/ai-tool-map.svg)

What each of the other tools does, and when to take it, is in the table on
[Developing with AI](/get_started/ai#the-tools).

## If the Assistant Has No Tools at All

For an assistant that can only read web pages, such as a chat in the browser,
paste [this text](/get_started/ai#paste-the-essentials) in front of your task.

## Next Steps

- [MCP Server](/advanced/mcp_server) - every tool, and the setup levels
  beyond step 3
- [Working Off-Stack](/advanced/working_off_stack) - the app-template of
  step 2
- [Agent-Operable Apps](/advanced/agents) - the other direction: an agent
  that uses a finished app
