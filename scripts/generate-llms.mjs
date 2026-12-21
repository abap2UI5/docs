#!/usr/bin/env node
/*
 * generate-llms — this documentation, in the form a machine can actually read.
 *
 * The case this exists for is the one nothing else covers. An agent with the
 * MCP server (abap2UI5/mcp-server) has tools. An agent working inside a checkout
 * has AGENTS.md and the skills. An agent that is simply ASKED "build me an
 * abap2UI5 app", with nothing but a web search, has neither - it lands on 70
 * rendered HTML pages wrapped in site navigation, or it falls back on training
 * data, where abap2UI5 still looks like `z2ui5_cl_xml_view`. That last one is
 * the failure we keep paying for.
 *
 * `llms.txt` is the convention for exactly that reader, and it is a WEB
 * convention: the file is fetched from the site, not from a repository. One
 * has existed in the framework repository for a while, which means only
 * somebody already inside the repository could find it - and they had no need
 * for it. So it is published here, from the source it describes.
 *
 * Three artefacts, all served from the site root:
 *
 *   llms.txt         the map: every page with its title and one line of what
 *                    it covers, plus the repositories around it. One fetch to
 *                    know what exists.
 *   llms-full.txt    the whole documentation as one markdown document. One
 *                    fetch instead of seventy, with no HTML in the way.
 *   <page>.md        each page as its own raw markdown, next to the .html, so
 *                    a specific chapter can be read without the full text.
 *
 * Generated at BUILD time and gitignored rather than committed: unlike the
 * sample links, nothing here is a claim about another repository that could go
 * stale between builds - it is a projection of the pages next to it, so the
 * only correct copy is the one made from the pages as they are. `npm run
 * docs:build` runs it, which means the deploy workflow does too.
 *
 * The page list is the SIDEBAR, not a directory walk: an agent should meet the
 * documentation in the order a reader does, and a page that is in the tree but
 * in no sidebar is a page nobody navigates to. Those are reported, and still
 * published, because being hard to find is not a reason to hide it from the
 * one reader that would have found it.
 */
import fs from 'fs';
import path from 'path';
import { countCatalogue } from './lib/catalogue.mjs';
/* The page walk and the two things read out of a page are in lib/pages.mjs,
 * shared with generate-search.mjs: what counts as a page of this site is one
 * answer, not one per generator. */
import {
  ROOT, DOCS, SITE,
  sidebarPages, markdownFiles, mdSuffix, linkOf, fileOf,
  stripFrontmatter, describe, title, fenceTracker,
} from './lib/pages.mjs';
import { declaredRelease } from './lib/release.mjs';

const PUBLIC = path.join(DOCS, 'public');

/* ------------------------------------------------------------- the pages */

/* -------------------------------------------------------------------- run */

/* How big each sample corpus is. These were typed into the index by hand and
 * went stale the way a hand-typed number does: "152 complete apps" and "~400
 * ports", next to a PAGE of this same site giving three different figures.
 * A wrong count in the one file written to be quoted verbatim is the worst
 * place in the repository to keep one.
 *
 * So it is counted, never typed: from a sibling checkout when the workflow has
 * one, else from the catalogue.json each sample repository publishes at its
 * root - the same file, so the two paths cannot answer differently - and when
 * neither is reachable the phrase simply carries no number. The checkout steps
 * are continue-on-error and the fetch can 404 or time out; both cost only the
 * figure, and that is the right trade: the sentence an agent needs is "ask
 * SAMPLES.md before writing an app", not the size of the haystack.
 *
 * Counted ONCE per repository, here, so the phrase in llms.txt and the log
 * line at the bottom cannot come from two different attempts. */
const corpus = new Map();
for (const repo of ['samples', 'samples-controls', 'samples-stack']) {
  corpus.set(repo, await countCatalogue(repo, ROOT));
}
const counted = (repo, phrase) => {
  const c = corpus.get(repo);
  return c === null ? phrase : `${c.count} ${phrase}`;
};
/* The catalogue's size is the three repositories together, and it was typed:
 * "771", true on the day it was written and on no day since. Counted like the
 * other two figures, and left out when any one of the three could not be -
 * two thirds of a total is a wrong number, not a smaller one. */
const allThree = [...corpus.values()].every(Boolean)
  ? `${[...corpus.values()].reduce((sum, c) => sum + c.count, 0)} complete apps`
  : 'complete apps';

/* Root-relative links, absolute. A page links `/cookbook/model/trees`, which
 * the HTML build bases at /docs/ - but the raw twin of the page and
 * llms-full.txt are served as they are, under /docs/, where `/cookbook/…`
 * resolves to the ORIGIN root: another repository's site, and a 404. An agent
 * following a link out of a markdown page got nothing. So every `](/…)`
 * outside a fence becomes the published URL - a page as its own `.md` twin,
 * which is what this reader is reading, an asset as itself, the #section
 * kept. */
const absoluteLink = (target) => {
  const [at, hash] = target.split(/#(.*)/s);
  const last = at.split('/').pop();
  const to = at === '/' ? '/'
    : at.endsWith('.html') ? `${at.slice(0, -5)}.md`
      : last.includes('.') ? at
        : mdSuffix(at);
  return `${SITE}${to}${hash !== undefined ? `#${hash}` : ''}`;
};
/* A RELATIVE link (`](../cookbook/x)`) is the same trap one step removed:
 * llms-full.txt is served from /docs/, so it resolved against that and left
 * the site. It is resolved against the page it was written in, and then goes
 * the way a root-relative one does. */
const relativeLink = (target, link) => {
  const url = new URL(target, `https://x${link}`);
  return absoluteLink(url.pathname + (url.hash ? `#${decodeURIComponent(url.hash.slice(1))}` : ''));
};
/* Inside a fence a link is code, not a link, and stays as written. Which line
 * is inside one is lib/pages.mjs's answer (`fenceTracker( )`, markdown-it's
 * rules), not a toggle of our own: a toggle on any ``` closed a ````md fence
 * on the ``` inside it and rewrote the listing's links from there on. */
function absoluteLinks(markdown, link) {
  const inFence = fenceTracker();
  return markdown.split('\n').map((line) => {
    if (inFence(line)) return line;
    return line
      .replace(/\]\((\/(?!\/)[^)\s]*)/g, (m, target) => `](${absoluteLink(target)}`)
      .replace(/\]\((\.\.?\/[^)\s]*)/g, (m, target) => `](${relativeLink(target, link)}`);
  }).join('\n');
}

const pages = sidebarPages();
const linked = new Set(pages.map((p) => p.link));

// pages that exist but sit in no sidebar - reported, and appended so the agent
// still gets them
const orphans = markdownFiles(DOCS)
  .map(linkOf)
  .filter((l) => !linked.has(l) && l !== '/')
  .sort();

const read = new Map();
for (const link of [...linked, ...orphans]) {
  const file = fileOf(link);
  if (!fs.existsSync(file)) {
    throw new Error(`the sidebar links ${link}, which is not a page (${path.relative(ROOT, file)})`);
  }
  read.set(link, fs.readFileSync(file, 'utf8'));
}

/* --- llms.txt: the map ---------------------------------------------------- */

const bySection = new Map();
for (const p of pages) {
  if (!bySection.has(p.section)) bySection.set(p.section, []);
  bySection.get(p.section).push(p);
}

const entry = (p) => {
  const body = read.get(p.link);
  const note = describe(body);
  return `- [${title(body, p.text)}](${SITE}${mdSuffix(p.link)})${note ? `: ${note}` : ''}`;
};

const index = [
  '# abap2UI5',
  '',
  '> Build SAP UI5 applications purely in ABAP - no JavaScript, OData or RAP',
  '> required. One ABAP class per app: the framework renders the UI5 XML view,',
  '> binds ABAP data both ways and dispatches events over stateless HTTP',
  '> roundtrips. Runs from NetWeaver 7.02 to ABAP Cloud, on-premise and cloud.',
  '',
  'This is the documentation site, written for people and published here in',
  'markdown so a machine can read the same thing. Every link below is the raw',
  'source of a page; drop the `.md` for the rendered version.',
  '',
  /* The answers a question needs no page for, in one place: what a model is
   * asked first - is it free, what does it run on, how is it installed - and
   * what it would otherwise have to assemble from six pages, with the risk of
   * assembling it wrong. Every line is a fact a page states; the release
   * number is the one the bar prints, held by check:version. */
  'The facts, for a question that needs no page:',
  '',
  `- Latest release: ${declaredRelease(ROOT)} - every release lists its changes in the [release notes](${SITE}/resources/changelog.md)`,
  '- License: MIT, commercial use included - no license key, no per-user fee, no subscription, no BTP required',
  '- Runs on: SAP NetWeaver AS ABAP 7.02 and later, S/4HANA on-premise and private cloud, BTP ABAP Environment and',
  '  S/4HANA Public Cloud (ABAP Cloud, released APIs only); the frontend is SAPUI5 or OpenUI5, 1.71 to 2.x, from a CDN',
  '  or the UI5 the system ships - a system without internet access is fine',
  '- Install: one abapGit pull of https://github.com/abap2UI5/abap2UI5 - it brings the ICF node /sap/bc/z2ui5 and the',
  '  launchpad BSP; the `X.Y.Z-702` tag below 7.50, the `X.Y.Z-cloud` tag on ABAP Cloud (HTTP service, app deployed separately)',
  '- An app: one ABAP class implementing `z2ui5_if_app`; `main( )` runs on every roundtrip, the view is UI5 XML built in',
  '  ABAP, data is bound both ways, and the app is stateless like any other UI5 app',
  '- Not for: offline apps or real-time collaboration; the layout editor emits a class, there is no designer at runtime',
  '- Support: the community, on GitHub issues and Slack; no vendor and no SLA',
  '- Tooling: a browser playground at https://abap2ui5.github.io/browser-playground/ that runs an app with no SAP system,',
  '  a drag-and-drop layout editor that emits one app class, an MCP server with a Claude Code plugin, a VS Code',
  '  extension, a linter (`@abap2ui5/linter` on npm, also a GitHub Action), and a headless frontend that tests an app',
  `  in ABAP Unit - all on [Tooling](${SITE}/advanced/tooling.md), in the order a developer meets them`,
  '',
  '- [llms-full.txt](' + SITE + '/llms-full.txt): the whole documentation as one',
  '  document, if you would rather fetch it once than page by page',
  '',
  /* THE ONE FILE AN ASSISTANT WRITING AN APP NEEDS, named before anything
   * else it could pick. It lives in the framework repository, so no page of
   * this site is it, and this file only reached it through Developing with
   * AI - measured 2026-11-30: an assistant that read this file went there by
   * that detour, and one that did not take it wrote the app from six pages. */
  '- **Writing an app? Read [the agent guide](https://raw.githubusercontent.com/abap2UI5/abap2UI5/main/docs/agents/building-apps.md)',
  '  first**: one self-contained file with the app template, the lifecycle, the view builder, binding, events, popups,',
  '  navigation and how to check a class without an SAP system. Build the app from the framework alone, with no',
  '  dependency beyond abap2UI5',
  '',
  /* The framework repository publishes a file of the same name describing the
   * CODE - the src/ layering, the public API, where each concept is
   * implemented. Its copy points here for the prose; without this line the
   * pairing is only visible from that side, and a reader who arrived at the
   * documentation first never learns the other half exists. */
  '- [the code map](https://github.com/abap2UI5/abap2UI5/blob/main/llms.txt): the same',
  '  idea for the framework source - the package layering, the public API and',
  '  where each concept lives. This file maps the prose, that one maps the code',
  '',
  /* THE TWO ANSWERS THIS FILE COULD NOT GIVE. An assistant writing abap2UI5
     asks "has somebody already built this?" and "what exactly does the client
     interface offer?", and the answer to both is published - every sample
     class with an index of its own, and the interface generated from the
     source - and neither was named here. Both are one fetch. */
  '- [the playground](https://abap2ui5.github.io/browser-playground/llms.txt): how to open a class in the',
  '  browser by URL, how to embed a running example in a page of your own, and',
  '  where the samples are as data',
  `- [the sample catalogue](https://abap2ui5.github.io/samples-site/): ${allThree}`,
  '  from three repositories, each with a page of its own and the',
  '  class in full. [apps.json](https://abap2ui5.github.io/browser-playground/samples/apps.json) is the whole index as data:',
  '  what each sample builds, the controls and libraries it needs, the oldest',
  '  UI5 release it runs on, and whether it runs in a browser with no system',
  '- [client-api.json](' + SITE + '/api/client-api.json): every method, parameter and',
  '  constant of `z2ui5_if_client` at this release, generated from the source -',
  '  the same reference as the API page, as data',
  /* The names a model learned from old examples - z2ui5_cl_xml_view,
     _bind_edit( ), z2ui5_cl_pop_to_confirm - and what became of each. The
     deprecations page says it in prose; this is the same table as one fetch,
     generated from it (generate-deprecations.mjs). */
  '- [deprecations.json](' + SITE + '/api/deprecations.json): every abap2UI5 name that',
  '  was deprecated, removed or moved to another repository - its status, the',
  '  release, what to write instead and where it went. Check a name against',
  '  this before writing it from memory',
  '',
  ...[...bySection].flatMap(([section, list]) => [
    `## ${section}`,
    '',
    ...list.map(entry),
    '',
  ]),
  ...(orphans.length
    ? ['## Other pages', '',
      ...orphans.map((link) => entry({ link, text: link.split('/').pop() })), '']
    : []),
  '## Beyond the documentation',
  '',
  '- [abap2UI5](https://github.com/abap2UI5/abap2UI5): the framework. `AGENTS.md`',
  '  is the briefing for changing it; `src/02/z2ui5_if_client.intf.abap` is the',
  '  complete API an app may call, with inline documentation',
  `- [samples](https://github.com/abap2UI5/samples): ${counted('samples', 'complete apps, one')}`,
  '  class each. [`SAMPLES.md`](https://github.com/abap2UI5/samples/blob/main/SAMPLES.md)',
  '  lists all of them with search terms - ask it "is there a sample for X?"',
  '  before writing one',
  `- [samples-controls](https://github.com/abap2UI5/samples-controls): ${counted('samples-controls', 'ports')}`,
  '  of the official UI5 demo kit, plus `CAPABILITIES.md` - what abap2UI5 can and',
  '  cannot express',
  '- [samples-stack](https://github.com/abap2UI5/samples-stack): abap2UI5 combined',
  '  with OData, RAP, WebSockets and the Fiori Launchpad',
  '- [app-template](https://github.com/abap2UI5/app-template): starter repository',
  '  with both gates and CI already wired up - begin an app here',
  '- [linter](https://github.com/abap2UI5/linter): checks an app class and the',
  '  view it builds without an SAP system (CLI, GitHub Action, VS Code)',
  '- [mcp-server](https://github.com/abap2UI5/mcp-server): MCP server - query the sample',
  '  catalogue, validate a view, deploy, build, boot the app headless and get a',
  '  screenshot back. No SAP system needed',
  '',
  '## What to know before writing ABAP',
  '',
  '- An app is ONE class implementing `z2ui5_if_app`. Everything enters `main`,',
  '  which dispatches on `client->check_on_init( )`, `client->check_on_event( )`',
  '  and `client->check_on_navigated( )`.',
  '- Build the view with `z2ui5_cl_ui5_view_builder` and its `ele`/`tag`/`a`/`end`',
  '  verbs. Any other view builder that training data shows is superseded;',
  '  resources/deprecations.html names it, and nothing else on the site does.',
  '- Bind with `client->_bind( )`. It is bidirectional, and only the paths the',
  '  user edited travel back.',
  '- Every roundtrip is a fresh ABAP session. Nothing on the server survives',
  '  between two clicks unless it is in the app class, which is serialized.',
  '',
].join('\n');

/* --- llms-full.txt: everything ------------------------------------------- */

const chapter = (link, text) => {
  const body = absoluteLinks(stripFrontmatter(read.get(link)).trim(), link);
  return `\n\n---\n\n<!-- ${SITE}${link} -->\n\n${body}`;
};

const full = [
  '# abap2UI5 — the complete documentation',
  '',
  `Every page of ${SITE}, in sidebar order, as one document.`,
  'Each chapter is preceded by an HTML comment with its canonical URL.',
  ...pages.map((p) => chapter(p.link, p.text)),
  ...orphans.map((link) => chapter(link, link)),
  '',
].join('\n');

/* --- per-page markdown next to the html ---------------------------------- */

let written = 0;
for (const [link, body] of read) {
  const out = path.join(PUBLIC, mdSuffix(link).slice(1));
  fs.mkdirSync(path.dirname(out), { recursive: true });
  fs.writeFileSync(out, `<!-- ${SITE}${link} -->\n\n${absoluteLinks(stripFrontmatter(body).trim(), link)}\n`);
  written += 1;
}

fs.writeFileSync(path.join(PUBLIC, 'llms.txt'), `${index}\n`);
fs.writeFileSync(path.join(PUBLIC, 'llms-full.txt'), full);

const kb = (s) => `${Math.round(s / 1024)} kB`;
console.log(`llms.txt: ${pages.length} pages in ${bySection.size} sections (${kb(index.length)})`);
/* Say it out loud, because "no catalogue" and "counted" produce different
 * files and both are valid - the only way to notice a number went missing that
 * should have been there, or arrived from the fallback when a checkout was
 * expected, is to be told which ones were taken and from where. */
for (const repo of corpus.keys()) {
  const c = corpus.get(repo);
  console.log(`  ${repo}: ${c === null ? 'no catalogue anywhere — published without a count' : `${c.count} apps (${c.source})`}`);
}
console.log(`llms-full.txt: ${kb(full.length)}`);
console.log(`${written} page(s) published as raw markdown under docs/public/`);
if (orphans.length) {
  console.log(`\n${orphans.length} page(s) are in no sidebar - published, but nothing navigates to them:`);
  for (const link of orphans) console.log(`  ${link}`);
}
