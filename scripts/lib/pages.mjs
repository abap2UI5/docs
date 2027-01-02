/*
 * pages — the site's own pages, as the sidebar declares them, plus the two
 * things every generator wants out of one: its title and its first sentence.
 *
 * This was all inside generate-llms.mjs, which was the only program that
 * needed it. The search index is the second, and a second copy of "what is a
 * page of this site" is exactly the kind of copy that answers differently six
 * months later — the sidebar grows a section, one generator learns about it
 * and the other does not. So the walk lives here, both import it, and a page
 * added to the sidebar is added to llms.txt AND to the search in one edit.
 *
 * The sidebar is the source, not the file tree: a page in no sidebar is a page
 * nobody navigates to. Those exist (generate-llms.mjs reports them), and each
 * caller decides what to do with them — `orphanPages( )` is that list.
 */
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import config from '../../docs/.vitepress/config.mjs';

export const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../..');
export const DOCS = path.join(ROOT, 'docs');

/** Where this site is published. */
export const SITE = 'https://abap2ui5.github.io/docs';

/** Every sidebar entry with a local link, in sidebar order, first one wins:
 *  several groups deliberately point their own heading at their first page. */
export function sidebarPages() {
  const seen = new Set();
  const out = [];
  const walk = (nodes, section) => {
    for (const node of nodes || []) {
      // a top-level group names the section everything under it belongs to
      const here = section ?? node.text;
      if (node.link?.startsWith('/') && !seen.has(node.link)) {
        seen.add(node.link);
        out.push({ section: here, text: node.text, link: node.link });
      }
      walk(node.items, here);
    }
  };
  walk(config.themeConfig.sidebar, null);
  return out;
}

export function markdownFiles(dir, out = []) {
  for (const name of fs.readdirSync(dir)) {
    if (name === '.vitepress' || name === 'public' || name === 'node_modules') continue;
    const full = path.join(dir, name);
    if (fs.statSync(full).isDirectory()) markdownFiles(full, out);
    else if (full.endsWith('.md')) out.push(full);
  }
  return out;
}

/* A page link and the file behind it are NOT a plain `.md` suffix apart.
 * VitePress serves `<dir>/index.md` at `<dir>/`, so the trailing slash IS the
 * index page, and `docs/index.md` (the home page) is the same rule at the
 * root - which is why the orphan filter below used to carry a hand-written
 * `/index` exception. Everything that converts between the two goes through
 * mdSuffix, or a directory index resolves to `<dir>/.md` and takes the build
 * down, which is exactly what happened the first time a section grew one. */
export const mdSuffix = (link) => (link.endsWith('/') ? `${link}index.md` : `${link}.md`);
export const linkOf = (file) => {
  const rel = path.relative(DOCS, file).replace(/\\/g, '/');
  if (rel === 'index.md') return '/';
  if (rel.endsWith('/index.md')) return `/${rel.slice(0, -'index.md'.length)}`;
  return `/${rel.replace(/\.md$/, '')}`;
};
export const fileOf = (link) => path.join(DOCS, mdSuffix(link).slice(1));

/** The pages that exist and sit in no sidebar — published, navigated to by
 *  nothing. The home page is not one of them: the brand and the bar's first
 *  item are its navigation. */
export function orphanPages(pages = sidebarPages()) {
  const linked = new Set(pages.map((p) => p.link));
  return markdownFiles(DOCS).map(linkOf).filter((l) => !linked.has(l) && l !== '/').sort();
}

/* ------------------------------------------------------------ the content */

export const stripFrontmatter = (text) => text.replace(/^---\r?\n[\s\S]*?\r?\n---\r?\n/, '');

/** The first real sentence of a page, for the one-line note in the index.
 *
 *  The WHOLE first paragraph is collected before cutting: the sources are hard
 *  wrapped, so stopping at the newline would end half the notes mid-sentence.
 *
 *  Link syntax and `*` emphasis are flattened, and backticks with them - but
 *  NOT the underscore. Almost every identifier this documentation is about
 *  carries one (`_bind`, `check_on_init`, `s_device`), and an index that
 *  advertises `client->bind( )` is worse than no index: it is a plausible,
 *  citable, wrong API name aimed at the one reader least able to notice. */
/** What a page says about itself, in one line: the `description` it declares,
 *  else the first sentence of it.
 *
 *  The declared one wins because somebody wrote it FOR this purpose. It was
 *  not being asked: In a Nutshell opens with the standfirst "Build UI5 Apps
 *  Purely in ABAP", so that is what stood beside it in llms.txt and under it
 *  in the search box - the project's slogan, where the page's own frontmatter
 *  says "What abap2UI5 is, on one page — UI5 apps written purely in ABAP, how
 *  the framework works, what it runs on, and where it fits." */
export function describe(body) {
  const fm = body.match(/^---\r?\n([\s\S]*?)\r?\n---/);
  const declared = fm && fm[1].match(/^description:\s*(.+)$/m);
  const said = declared && declared[1].trim().replace(/^["']|["']$/g, '');
  return said || summarise(body);
}

/** A fence tracker that reads fences the way markdown-it does: ``` or ~~~,
 *  three or more, up to three spaces in, and closed only by the same mark at
 *  least as long with nothing after it. A bare startsWith('```') missed ~~~
 *  fences and closed a ````md fence on the ``` inside it, so headings inside a
 *  listing were indexed and a real one after it got a dead `-1` anchor. */
export function fenceTracker() {
  let fence = null;
  return (line) => {
    const f = /^ {0,3}(`{3,}|~{3,})(.*)$/.exec(line);
    if (f) {
      if (!fence) { fence = f[1]; return true; }
      if (f[1][0] === fence[0] && f[1].length >= fence.length && !/\S/.test(f[2])) { fence = null; return true; }
    }
    return fence !== null;
  };
}

export function summarise(body) {
  const lines = stripFrontmatter(body).split('\n');
  const para = [];
  const inFence = fenceTracker();
  for (const line of lines) {
    if (inFence(line)) continue;
    const t = line.trim();
    if (!para.length) {
      if (!t || t.startsWith('#') || t.startsWith(':::') || t.startsWith('|') || t.startsWith('<')) continue;
      para.push(t);
      continue;
    }
    if (!t) break; // the paragraph ended
    para.push(t);
  }
  const plain = para.join(' ')
    .replace(/\[([^\]]+)\]\([^)]*\)/g, '$1')
    .replace(/[*`]/g, '')
    .replace(/\s+/g, ' ')
    .trim();
  if (!plain) return '';
  /* SENTENCES UNTIL IT SAYS SOMETHING, then stop.
   *
   * This used to cut at the FIRST sentence end, and a page whose first
   * sentence is short then went out into the world described by it: "abap2UI5
   * has no e-mail control of its own", "All examples in these docs work
   * without EML", "Barcode scanning is common in enterprise apps". That is a
   * premise, not a description - it is the half of the paragraph that says
   * what the page is NOT about, and the sentence after it is the one that says
   * what it is. Thirty-four of the hundred and fifty pages that declare no
   * description of their own were under sixty characters, and the median was
   * 84. A snippet has room for about 155.
   *
   * So: take sentence ends until there are at least 110 characters, and stop
   * at the last one that stays under 200 - a description is a paragraph's
   * opening, not the paragraph. A question mark and an exclamation mark end a
   * sentence as a full stop does - a page that opens "Why one class? Because
   * …" was cut after the answer, or not at all - and a period inside
   * `sap.m.Table` or `1.71` is still not a sentence end. One sentence
   * that is already long enough is still one sentence, and a paragraph with
   * nothing more in it stays as short as it is.
   *
   * Trimmed, because two of the three cuts land ON a space: the dash forms
   * match `\s—\s`, and keeping the character at the cut keeps that space. It
   * showed up as "…control of its own " under a search hit, in the note beside
   * an llms.txt entry, and in the meta description of two pages. */
  let first = '';
  for (const end of plain.matchAll(/[.?!](?=\s|$)|:\s—|\s—\s/g)) {
    if (end.index <= 40) continue;
    /* A DASH ENDS A FIRST SENTENCE AND NEVER EXTENDS ONE. The two dash forms
       are here because a page can open with a sentence that never reaches a
       full stop; cutting a LATER one at a dash stops mid-clause, and it did:
       "...two additional database tables (z2ui5_t_99 and z2ui5_t_98", with the
       bracket still open, and "What it cannot do is find out whether the app
       works". Past the first sentence, only a sentence end will do. */
    if (first && !/^[.?!]/.test(end[0])) continue;
    const candidate = plain.slice(0, end.index + 1).trim();
    /* AND NOT INSIDE A BRACKET. The quickstart opens "Pull abap2UI5 with
       abapGit. (New to abapGit? Install it first — see ...)", and the cut at
       that dash ends the description four words into an aside, with the
       bracket still open. A candidate that opened something it did not close
       is not a sentence; the next one is tried instead. */
    if ((candidate.match(/\(/g) || []).length !== (candidate.match(/\)/g) || []).length) continue;
    if (first && candidate.length > 200) break;
    first = candidate;
    if (first.length >= 110) break;
  }
  if (!first) first = plain.trim();
  return first.length > 220 ? `${first.slice(0, 217)}...` : first;
}

export const title = (body, fallback) =>
  (stripFrontmatter(body).match(/^#\s+(.+?)\s*$/m) || [, fallback])[1].trim();

/** Every `##`/`###` heading on a page, flattened — what a reader is actually
 *  looking for when they type two words into a search box. Anchors are
 *  VitePress's own slug (slugify below), made unique the way markdown-it-anchor
 *  does it - the second `## EML` on a page is `eml-1`. */
export function headings(body) {
  const out = [];
  const seen = new Map();
  const inFence = fenceTracker();
  for (const line of stripFrontmatter(body).split('\n')) {
    if (inFence(line)) continue;
    /* Every heading counts towards the de-duplication - the title of the
       page takes its slug first, so a `## EML` under `# EML` is `eml-1` -
       and only the second and third level are indexed. */
    // Every level takes its slug (`#### Setup` makes a later `## Setup`
    // `setup-1`, as the renderer does); only the second and third are listed.
    const m = /^ {0,3}(#{1,6})\s+(.+?)\s*$/.exec(line);
    if (!m) continue;
    // `## Before Go-Live {#four-defaults}`: the id written in the heading is
    // its anchor, verbatim, and the braces are not part of its text.
    const custom = /\s*\{#([^\s}]+)\}$/.exec(m[2]);
    const raw = custom ? m[2].slice(0, custom.index) : m[2];
    const text = raw.replace(/\[([^\]]+)\]\([^)]*\)/g, '$1').replace(/[*`]/g, '').trim();
    if (!text) continue;
    const slug = custom ? custom[1] : slugify(text);
    const n = seen.get(slug) ?? 0;
    seen.set(slug, n + 1);
    if (m[1].length === 1 || m[1].length > 3) continue;
    out.push({ text, anchor: custom || n === 0 ? slug : `${slug}-${n}` });
  }
  return out;
}

/** The id VitePress gives a heading - `@mdit-vue/shared`'s slugify, copied
 *  rather than imported so this file stays runnable without VitePress's tree
 *  (the playground's build calls into it). What it does that a plain
 *  "non-word runs to a dash" did not: a heading starting with a digit gets an
 *  underscore in front (`## 3. First Launch` is `_3-first-launch`), and a
 *  character outside its fixed list - an arrow, a dash of the long kind -
 *  stays in the id. 93 of the index's 737 heading links were dead before
 *  this matched the real ids. */
const rControl = /[\u0000-\u001f]/g;
const rSpecial = /[\s~`!@#$%^&*()\-_+=[\]{}|\\;:"'\u201c\u201d\u2018\u2019<>,.?/]+/g;
const rCombining = /[\u0300-\u036F]/g;
export const slugify = (str) => str
  .normalize('NFKD')
  .replace(rCombining, '')
  .replace(rControl, '')
  .replace(rSpecial, '-')
  .replace(/-{2,}/g, '-')
  .replace(/^-+|-+$/g, '')
  .replace(/^(\d)/, '_$1')
  .toLowerCase();

/* Words that are in every page of every documentation and therefore identify
 * none of it. Kept short on purpose: this is a size measure, not a language
 * model, and a word wrongly dropped is a search that finds nothing. */
const EVERYWHERE = new Set(('a an and are as at be by can for from has have in into is it its not of on or that the'
  + ' this to with you your will would there their they them then than so if but do does what when which who how'
  + ' one two also all any each more most other some such only own same too very just about after before both')
  .split(' '));

/** Every distinct word on a page, for a search that has to find a chapter by a
 *  term that appears in its third paragraph.
 *
 *  Titles and headings are matched separately and weigh far more; this is the
 *  long tail - the page that explains carousels without the word in any
 *  heading. Kept as DISTINCT words rather than as the text: the index is
 *  fetched by a reader who is mid-keystroke, and prose repeated verbatim is
 *  weight bought for nothing. Fenced code is deliberately included - a control
 *  or a method name is exactly what somebody types into this box. */
export function terms(body) {
  const seen = new Set();
  /* The same split the query goes through in scripts/lib/search-engine.js: the dot
   * and the underscore stay INSIDE a word, because `sap.m.Table` and
   * `nav_app_call` are single things a reader types, and everything else -
   * `->` above all - is a boundary. The two rules have to agree or a word
   * indexed as one token is searched for as two. */
  for (const w of stripFrontmatter(body).toLowerCase().split(/[^\p{L}\p{N}._]+/u)) {
    const word = w.replace(/^[._]+|[._]+$/g, '');
    if (word.length < 3 || word.length > 40 || EVERYWHERE.has(word)) continue;
    // A number says nothing - except an HTTP status, which is what a reader
    // with a failing app has in hand.
    if (/^\d+$/.test(word) && !/^[45]\d\d$/.test(word)) continue;
    seen.add(word);
  }
  return [...seen].join(' ');
}
