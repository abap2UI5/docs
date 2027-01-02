---
outline: [2, 3]
description: Prompts to paste into an AI assistant with web access - each one yields a complete abap2UI5 app as one class, with demo data, no add-on and nothing to set up.
---
# Prompts to Try

Paste the first part and one of the apps below, together, into an AI assistant
that can read web pages. Each app is one complete ABAP class with demo data
built in. No add-on is needed and nothing has to be set up.

The first part sends the assistant to the app-building guide that ships with
the framework, so it writes the current API and not the one it remembers. Keep
it when you replace the app with your own description.

## The First Part

```text
Build an abap2UI5 app as ONE ABAP class.

Before writing code, read the current guide - the API changed and older
examples no longer compile:
https://raw.githubusercontent.com/abap2UI5/abap2UI5/main/docs/agents/building-apps.md
Signatures of the client API, if you need one:
https://raw.githubusercontent.com/abap2UI5/abap2UI5/main/docs/agents/client-api.md
Working samples to learn a control or a pattern from (drag and drop, a timer,
a calendar, a download) - search the index, then read the class:
https://abap2ui5.github.io/browser-playground/samples/apps.json

Rules:
- one class implementing z2ui5_if_app, no other objects
- no dependency beyond abap2UI5 (no add-ons)
- demo data built in the class, no database access
- only controls available in UI5 1.71
- you cannot compile the class, so say that, and at the end tell me how to
  check it: paste it into https://abap2ui5.github.io/browser-playground/,
  which reports ABAP syntax errors with their line and starts the app; and
  npx @abap2ui5/linter, which checks the view but not the ABAP syntax
```

The rule about demo data is what lets the class run in the
[browser playground](https://abap2ui5.github.io/browser-playground/){target="_self"},
which has no business tables. Take it out when the app reads your own tables.

## Live Order Cockpit

Orders arrive by themselves every five seconds. Four tiles follow them with
an arrow up or down, a click on a tile filters the table, and the rows shown
download as CSV.

```text
The app: a live order cockpit. Class name zcl_live_cockpit.
- new orders arrive by themselves: every five seconds a timer adds one
  random demo order at the top of the table; a "Pause" / "Resume" button
  stops and restarts it, and a line shows when the last order came in
- at the top four KPI tiles computed from the data: orders today, revenue
  today, average order value, overdue orders - each with an arrow that shows
  whether the figure went up or down with the last order
- clicking the "orders today" or the "overdue orders" tile filters the table
  to those orders; clicking it again shows all orders. Keep the tile texts
  short enough not to be cut off
- the table shows number, customer, time, amount and a colored status; a
  search field filters by customer
- clicking a row opens a dialog with the order and its items
- a "Download CSV" button downloads the rows currently shown
- an order is open, shipped or overdue - exactly one of the three; start
  with fifteen realistic demo orders
```

## Task Board with Drag and Drop

Cards with avatars, priorities and due dates, moved between three columns by
drag and drop.

```text
The app: a Kanban board with drag and drop. Class name zcl_kanban_board.
- three columns side by side: To Do, In Progress, Done - each with a counter
  and a limit in its header ("In Progress 3 / 4"); the header turns red when
  the limit is exceeded
- every task is a card: an avatar with the assignee's initials, the title,
  a colored priority, and a due date that is shown in red when it has passed
- cards are moved between columns by drag and drop; a toast says where the
  card went
- a search field filters the cards of all columns by title or assignee
- an "Add task" button opens a dialog with title (required), assignee,
  priority and due date; a date that does not exist is rejected; clicking a
  card opens the same dialog to edit or delete the task
- start with ten realistic demo tasks, some of them overdue
```

## Team Planning Calendar

One row per person, appointments in a color per kind, and a dialog to add,
change and delete them.

```text
The app: a team planning calendar. Class name zcl_team_calendar.
- a planning calendar (sap.m.PlanningCalendar) with one row per team member
  - six people with name, role and an avatar with their initials
- appointments in colors by kind: vacation, customer visit, training,
  on-call duty - with a legend that explains the colors
- the current week, Monday to Sunday, is shown at the start, with buttons or
  the calendar's own header to move to other weeks
- clicking an appointment opens a dialog to edit or delete it
- an "Add" button opens the same dialog to create one: person, kind, title,
  from date, to date - title and dates are required and "to" may not be
  before "from"
- above the calendar a line per kind: how many appointments of it are in
  the week shown
- start with about twenty realistic demo appointments around today's date
```

## Check What You Get

An assistant without an SAP system has not run the class it hands you, and
now and then a class does not compile. Two checks need no system either:

- Paste the class into the
  [browser playground](https://abap2ui5.github.io/browser-playground/){target="_self"}.
  It checks the ABAP, names the line of a syntax error, and starts the app
  when there is none. Do this one first.
- Run the [linter](/advanced/linter) on the file, with Node.js 22 or newer:
  `npx @abap2ui5/linter zcl_live_cockpit.clas.abap`. The file name has to end
  in `.clas.abap`. It reads the view the class builds and reports controls and
  properties UI5 does not have. It does not check the ABAP syntax.

Hand an error back to the assistant as it is printed. One line and its
message are usually all it needs to correct the class.

To run the app in your system, create the class there, activate it and
[start it by URL](/get_started/hello_world#starting-an-app-by-url). The system
needs [abap2UI5 installed](/get_started/quickstart).

An assistant with no web access cannot read the guide and will write an older
API. [Developing with AI](/get_started/ai) has the setup for the assistant
you work with every day.
