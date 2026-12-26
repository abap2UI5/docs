#!/usr/bin/env node
// Checks the ABAP examples in this documentation against the real thing.
//
// Why: this repository taught `z2ui5_cl_xml_view` on 52 of 122 pages long
// after the framework had frozen that class, and nothing noticed - the pages
// build, the links resolve, and prose has no compiler. The code in a fenced
// block is the one part of a documentation site that CAN be checked, so it is.
//
// Two gates, the same two every abap2UI5 project runs:
//
//   abaplint      does the class compile against the framework at all
//   abap2ui5lint  does the view it builds use controls, properties and enum
//                 values that exist on the UI5 floor this documentation
//                 targets - the property gate, which is what catches an
//                 example that drifted away from the API
//
// Scope: a complete class (DEFINITION and IMPLEMENTATION) that builds a view
// with z2ui5_cl_ui5_view_builder. That is where the drift this check exists
// for lives, and those examples are self-contained by nature.
//
// Deliberately out of scope, because failing on them would say nothing about
// the documentation: fragments showing three lines of a method (they cannot
// be compiled alone), ICF handler classes (if_http_extension is on-premise
// and in no API mirror this can clone), partial interface implementations
// used to show one method of z2ui5_if_exit, and examples built on an add-on
// repository such as the launchpad's z2ui5_if_lp_kpi. The limit is real: a
// drifted fragment still passes. Prefer a complete view-building class.
//
// Pages still carrying the "previous view builder" banner are skipped, and
// counted so the number stays visible. That is deliberate and it clears
// itself: migrating a page means deleting its banner, which is exactly what
// puts the page under this gate. The count only ever goes down.
//
// Usage: node scripts/check-examples.mjs [--keep]

import { execFileSync } from 'node:child_process';
import { mkdtempSync, mkdirSync, writeFileSync, readFileSync, rmSync, readdirSync, statSync } from 'node:fs';
import { join, dirname } from 'node:path';
import { fileURLToPath } from 'node:url';
import os from 'node:os';
import { frameworkRef } from './lib/release.mjs';
import { NEEDS_A_SYSTEM } from '../docs/.vitepress/playground.mjs';

const ROOT = join(dirname(fileURLToPath(import.meta.url)), '..');
const DOCS = join(ROOT, 'docs');
const KEEP = process.argv.includes('--keep');

/* WHICH framework do these examples have to compile against?
 *
 * main - see frameworkRef in lib/release.mjs for why this used to be the
 * release and no longer is. In short: releases are monthly, merges are daily,
 * and a page that cannot be corrected until the next tag is a page that
 * teaches the old API for weeks. The sample corpora already compile against
 * main for the same reason.
 */
const REF = frameworkRef();

/* `public` is static assets, and since scripts/generate-llms.mjs it also holds
 * a raw-markdown COPY of every page, written on each build. Walking into it
 * would check every fence twice and, worse, report the copy under its copied
 * path - so a page on an allowlist here would be exempt under one name and
 * reported under the other. */
const walk = (dir) =>
  readdirSync(dir).flatMap((e) => {
    const p = join(dir, e);
    if (e === '.vitepress' || e === 'node_modules' || e === 'public') return [];
    return statSync(p).isDirectory() ? walk(p) : [p];
  });

/* RAP/EML and HANA-only SQL: real ABAP that needs a CDS entity, a behavior
 * definition or a HANA database to compile at all. abaplint has none of them
 * here, so the parse error is about this check's environment, not about the
 * example. The list is playground.mjs's NEEDS_A_SYSTEM - the Run button
 * refuses the same examples for the same reason, and two copies had drifted. */

const skipped = [];
const unmigrated = [];

/* The FRAGMENT gate. Everything above needs a whole class, and most of the
 * view code in this documentation is not one - it is four lines showing how a
 * binding string is written. Those fragments are the majority of what a reader
 * copies, and nothing looked at them: thirty of them were still calling
 * `)->input( )`, `)->column( )`, `)->checkbox( )` on pages whose complete
 * examples had long been migrated.
 *
 * They cannot be compiled, so this is the one thing that can be checked
 * without a system: the CURRENT builder has five verbs, and a chain calling
 * anything else is calling a method of the frozen one. */
const VERBS = new Set(['ele', 'tag', 'a', 'end', 'stringify']);

/* The THIRD fluent chain in this documentation, after the view builder and
 * z2ui5_cl_ajson: RTTS. `CAST cl_abap_tabledescr( … )->get_table_line_type( )`
 * is `)->method(` like any view step, and the mid-chain regex below cannot see
 * the receiver that would tell it apart — the same reason ajson is skipped by
 * name rather than by receiver. Skipping the whole fence is wrong here: a page
 * that derives a type at runtime usually builds a view from it in the SAME
 * fence, and that view is exactly what this gate is for. So the RTTS calls are
 * named instead, and the view chain around them stays checked. */
const RTTI_CALLS = new Set([
  'get_components', 'get_table_line_type', 'get_relative_name', 'get_ddic_field_list',
  'describe_by_data', 'describe_by_name', 'get_ddic_header', 'applies_to_data',
]);

/* The gate had one blind spot, and it cost four more pages. `)->input( )` is
 * caught from its first character, but the SAME call written on its receiver -
 * `page->input( )` - is not, because the regex needs the closing paren of a
 * previous step to anchor on. A fragment that shows a single control naturally
 * opens with the variable, so the shape that escaped the gate is the shape a
 * one-control example is written in: `view->button( )` on the cheat sheet and
 * on style_css, `page->input( )` on device_model and three `page->smart_*( )`
 * calls on smart_controls outlived the migration that cleared every mid-chain
 * call in the tree.
 *
 * A receiver name cannot be recognised in general - it is whatever the page
 * called its variable - so the set of names that denote a view node is built
 * from the fence itself: anything assigned out of the builder, and anything
 * that calls one of the five verbs. `view` and `page` are seeded on top,
 * because a fragment showing one control has no chain around it to derive
 * from, and those two are the view root and the page node in every sample and
 * on every page here. */
const VIEW_NODE_SEED = ['view', 'page'];

/** The variables that hold a view node in this fence. */
function viewNodes(code) {
  const names = new Set(VIEW_NODE_SEED);
  /* assigned straight out of the builder, or out of a step of one */
  for (const m of code.matchAll(/DATA\(\s*([a-z_][a-z0-9_]*)\s*\)\s*=\s*(?:z2ui5_cl_ui5_view_builder=>|[a-z_][a-z0-9_]*->(?:ele|tag|end)\()/gi)) {
    names.add(m[1].toLowerCase());
  }
  /* or simply seen calling a verb - which no other object in this
   * documentation does, and which is the whole current API */
  for (const m of code.matchAll(/\b([a-z_][a-z0-9_]*)->(?:ele|tag|a|end|stringify)\(/gi)) {
    names.add(m[1].toLowerCase());
  }
  return names;
}

/* Pages that show the previous builder ON PURPOSE. The deprecation record is
 * a before/after table - "this is what you had, this is what you write now" -
 * so the old call is the content, not a leftover. */
const SHOWS_THE_OLD_API = new Set(['docs/resources/deprecations.md']);

function legacyFragments() {
  const out = [];
  for (const file of walk(DOCS).filter((f) => f.endsWith('.md')).sort()) {
    const page = file.slice(ROOT.length + 1);
    if (SHOWS_THE_OLD_API.has(page)) continue;
    const md = readFileSync(file, 'utf8');
    if (md.includes('This page still shows the previous view builder')) continue;
    for (const m of md.matchAll(/^```abap\b[^\n]*\n([\s\S]*?)^```/gm)) {
      const code = m[1];
      /* The other fluent API in this documentation. `z2ui5_cl_ui5_ajs` chains
       * the same way and its verbs are its own, so a fence building JSON is
       * not a view chain. Listed rather than guessed at from the receiver
       * name: most view fragments here start mid-chain, with no receiver to
       * read, and a heuristic that needs one would skip exactly the fragments
       * this gate exists for. */
      if (/z2ui5_cl_(?:ui5_ajs|ajson)/i.test(code)) continue;
      /* And the abap-cloud-gui add-on's report API: a class inheriting from
       * z2ui5_cl_cgui_report chains `screen->parameter( )` and
       * `list( )->write( )`, which are its verbs, not the view builder's
       * (advanced/report_migration shows a converted report). */
      if (/z2ui5_cl_cgui_/i.test(code)) continue;
      /* And SAP's XCO library, which is fluent throughout: an XLSX read is
       * `xco_cp_xlsx=>document->for_file_content( )->read_access( )->…`
       * (everyday/excel_import_rap). Its verbs are its own, and a fence that
       * reads a worksheet builds no view. */
      if (/\bxco_cp_/i.test(code)) continue;
      /* mid-chain: `)->input( )` */
      for (const call of code.matchAll(/\)->([a-z_][a-z0-9_]*)\(/gi)) {
        const verb = call[1].toLowerCase();
        if (!VERBS.has(verb) && !RTTI_CALLS.has(verb)) out.push({ page, call: `)->${call[1]}(` });
      }
      /* on the receiver: `page->input( )` */
      const nodes = viewNodes(code);
      for (const call of code.matchAll(/\b([a-z_][a-z0-9_]*)->([a-z_][a-z0-9_]*)\(/gi)) {
        if (!nodes.has(call[1].toLowerCase())) continue;
        if (VERBS.has(call[2].toLowerCase()) || RTTI_CALLS.has(call[2].toLowerCase())) continue;
        out.push({ page, call: `${call[1]}->${call[2]}(` });
      }
    }
  }
  return out;
}

const legacy = legacyFragments();
if (legacy.length) {
  const byPage = new Map();
  for (const { page, call } of legacy) byPage.set(page, [...new Set([...(byPage.get(page) || []), call])]);
  console.error(`check-examples: ${legacy.length} view chain step(s) on ${byPage.size} page(s) call a method of the`);
  console.error('frozen builder. The current one has five verbs: ele, tag, a, end, stringify.\n');
  for (const [page, calls] of byPage) console.error(`  - ${page}: ${calls.join(' ')}`);
  console.error('\nA fragment cannot be compiled, so this is the only check it gets — and it is');
  console.error('the code a reader copies most. Rewrite it with the current builder.');
  process.exit(1);
}

/* The second thing a fragment can be held to without a system: a STRING
 * TEMPLATE whose literal text runs over a line break. ABAP allows a line
 * break inside a template only within an embedded expression `{ … }`; the
 * literal text between `|` and `|` has to stay on one line, or the statement
 * does not parse. It is the natural way to wrap a long binding string - and
 * nine binding-string fragments on the Formatter, Binding and Deprecations
 * pages were written that way, none of which compiled. The complete classes
 * are compiled below and would fail there too; this is for the fragments,
 * which nothing compiles.
 *
 * A small lexer rather than a regex, because the three literal forms nest:
 * a template's `{ … }` holds code again, with its own `'…'`, `` `…` `` and
 * templates in it, and a `"` or a first-column `*` is a comment only in code. */
function templateLineBreaks(code) {
  const lines = [];
  const stack = ['code'];
  let line = 1;
  let column = 0;
  for (let i = 0; i < code.length; i++) {
    const c = code[i];
    const top = stack[stack.length - 1];
    if (c === '\n') {
      if (top === 'template') lines.push(line);
      line++;
      column = 0;
      continue;
    }
    column++;
    if (top === 'template') {
      if (c === '\\') { i++; column++; continue; }
      if (c === '{') stack.push('expression');
      else if (c === '|') stack.pop();
      continue;
    }
    if ((c === '*' && column === 1) || c === '"') {
      while (i + 1 < code.length && code[i + 1] !== '\n') i++;
      continue;
    }
    if (c === '`' || c === "'") {
      while (i + 1 < code.length && code[i + 1] !== c && code[i + 1] !== '\n') { i++; column++; }
      if (code[i + 1] === c) { i++; column++; }
      continue;
    }
    if (c === '|') stack.push('template');
    else if (top === 'expression' && c === '{') stack.push('expression');
    else if (top === 'expression' && c === '}') stack.pop();
  }
  return lines;
}

const wrappedTemplates = [];
for (const file of walk(DOCS).filter((f) => f.endsWith('.md')).sort()) {
  const md = readFileSync(file, 'utf8');
  for (const m of md.matchAll(/^```abap\b[^\n]*\n([\s\S]*?)^```/gm)) {
    const fenceLine = md.slice(0, m.index).split('\n').length;
    for (const at of templateLineBreaks(m[1])) {
      wrappedTemplates.push(`${file.slice(ROOT.length + 1)}:${fenceLine + at}`);
    }
  }
}
if (wrappedTemplates.length) {
  console.error(`check-examples: ${wrappedTemplates.length} string template(s) carry literal text over a line break:\n`);
  for (const at of wrappedTemplates) console.error(`  - ${at}`);
  console.error('\nOnly an embedded expression { … } may span lines in ABAP; the literal text of');
  console.error('a |…| template may not, and the statement does not compile. Close the template');
  console.error('on its line and continue with && |…|, or break inside a { … }.');
  process.exit(1);
}

/** Every fenced abap block that is a whole class. */
function examples() {
  const out = [];
  for (const file of walk(DOCS).filter((f) => f.endsWith('.md')).sort()) {
    const md = readFileSync(file, 'utf8');
    const pending = md.includes('This page still shows the previous view builder');
    for (const m of md.matchAll(/^```abap\b[^\n]*\n([\s\S]*?)^```/gm)) {
      const code = m[1];
      if (!/CLASS\s+\S+\s+DEFINITION/i.test(code)) continue;
      if (!/CLASS\s+\S+\s+IMPLEMENTATION/i.test(code)) continue;
      /* An example built on the FROZEN builder. Scope alone would let it
       * through - this check only picks up classes naming the current builder,
       * so a page that was never migrated is invisible to it rather than
       * failing it. That is how app_state_share.md kept a `z2ui5_cl_xml_view`
       * chain through a migration that touched every other page. A page
       * carrying the banner is declaring itself unmigrated and is exempt; a
       * page without one is claiming to be done. */
      if (/z2ui5_cl_xml_view\s*=>/i.test(code) && !pending) {
        unmigrated.push(file.slice(ROOT.length + 1));
        continue;
      }
      if (!/z2ui5_cl_ui5_view_builder/i.test(code)) continue;
      /* A class whose ABAP needs artefacts this check cannot clone. abaplint
       * parses against the framework and the released API mirror, and neither
       * carries a CDS entity, a behavior definition or a HANA-only SQL dialect
       * - so the example is refused for what it depends on rather than for
       * anything wrong with it, and refusing it says nothing about the
       * documentation. The VIEW half of these pages is exactly the same chain
       * as everywhere else and is read by the reader, not by this script. */
      if (NEEDS_A_SYSTEM.test(code)) { skipped.push(file.slice(ROOT.length + 1)); continue; }
      out.push({ file: file.slice(ROOT.length + 1), code, pending });
    }
  }
  return out;
}

const sidecar = (name) => `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_CLAS" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <VSEOCLASS>
    <CLSNAME>${name.toUpperCase()}</CLSNAME>
    <LANGU>E</LANGU>
    <DESCRIPT>documentation example</DESCRIPT>
    <STATE>1</STATE>
    <CLSCCINCL>X</CLSCCINCL>
    <FIXPT>X</FIXPT>
    <UNICODE>X</UNICODE>
   </VSEOCLASS>
  </asx:values>
 </asx:abap>
</abapGit>`;

/* DDIC fixtures. An example may read and write a Z table that the READER
 * creates: lock.md's soft lock is a row in a custom table, and the page prints
 * its schema field by field for exactly that reason. abaplint cannot clone a
 * table that exists only in the reader's system, and the alternative - putting
 * the whole example out of scope - would leave its view chain unchecked for
 * the sake of four DDIC fields. So the schema the PAGE documents is
 * materialized here and the example is compiled in full.
 *
 * A fixture is therefore a claim about a page, and `matchesItsPage` holds it
 * to one: every field and type below has to appear on the page, on one line,
 * the way the page prints its schema. Change the table on the page and this
 * fails until the fixture follows. */
const DDIC = [
  {
    name: 'z2ui5_sample_01',
    text: 'soft lock (documentation example)',
    page: 'docs/cookbook/expert_more/lock.md',
    fields: [
      ['MANDT', 'MANDT', true],
      ['VBELN', 'VBELN_VA', true],
      ['USERNAME', 'SYUNAME', false],
      ['LOCKED_AT', 'TIMESTAMPL', false],
    ],
  },
];

const tabl = ({ name, text, fields }) => `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>${name.toUpperCase()}</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <CLIDEP>X</CLIDEP>
    <DDTEXT>${text}</DDTEXT>
    <MASTERLANG>E</MASTERLANG>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>${name.toUpperCase()}</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
${fields.map(([field, type, key]) => `    <DD03P>
     <FIELDNAME>${field}</FIELDNAME>${key ? '\n     <KEYFLAG>X</KEYFLAG>' : ''}
     <ROLLNAME>${type}</ROLLNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <NOTNULL>X</NOTNULL>
     <COMPTYPE>E</COMPTYPE>
    </DD03P>`).join('\n')}
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

/* The domain behind TIMESTAMPL, DEC 21 with 7 decimals. The mirror of the SAP
 * standard API carries it without its DECIMALS (its data element TIMESTAMPL
 * has them), so abaplint reads a long time stamp as a packed number without
 * decimals - and from 2.120.152 on refuses `{ locked_at TIMESTAMP = USER }`,
 * which is valid ABAP. A file of the project wins over a dependency's. */
const TZNTSTMPL = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_DOMA" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD01V>
    <DOMNAME>TZNTSTMPL</DOMNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <DATATYPE>DEC</DATATYPE>
    <LENG>000021</LENG>
    <OUTPUTLEN>000027</OUTPUTLEN>
    <DECIMALS>000007</DECIMALS>
    <DDTEXT>UTC time stamp, long form</DDTEXT>
   </DD01V>
  </asx:values>
 </asx:abap>
</abapGit>`;

/** The page has to still print the schema this fixture supplies. */
function matchesItsPage({ name, page, fields }) {
  const md = readFileSync(join(ROOT, page), 'utf8');
  if (!md.toLowerCase().includes(name)) return `${page} no longer mentions ${name}`;
  const missing = fields
    .filter(([field, type]) => !md.split('\n').some((l) => l.includes(field) && l.includes(type)))
    .map(([field, type]) => `${field} ${type}`);
  return missing.length ? `${page} no longer documents ${name}: ${missing.join(', ')}` : null;
}

const drifted = DDIC.map(matchesItsPage).filter(Boolean);
if (drifted.length) {
  console.error('check-examples: a DDIC fixture no longer matches the page it stands in for:\n');
  for (const d of drifted) console.error(`  - ${d}`);
  console.error('\nThe fixture exists so the example compiles against the schema the page');
  console.error('prints. Update the fixture in this script, or the schema on the page.');
  process.exit(1);
}

const all = examples();
const pending = all.filter((e) => e.pending);
const found = all.filter((e) => !e.pending);
const pendingPages = new Set(pending.map((e) => e.file));
if (unmigrated.length) {
  const pages = [...new Set(unmigrated)];
  console.error(
    `check-examples: ${unmigrated.length} example(s) on ${pages.length} page(s) still build their view with`,
  );
  console.error('z2ui5_cl_xml_view, which is frozen, while the page carries no banner saying so:\n');
  for (const page of pages) console.error(`  - ${page}`);
  console.error('\nMigrate the example to z2ui5_cl_ui5_view_builder — that is what puts it under');
  console.error('this gate. A page that cannot be migrated yet says so with the banner.');
  process.exit(1);
}
if (found.length === 0) {
  console.error('check-examples: no view-building class example found — has the fence language or the builder name changed?');
  process.exit(1);
}

const dir = mkdtempSync(join(os.tmpdir(), 'a2ui5-docs-'));
mkdirSync(join(dir, 'src'));
const origin = new Map();

for (const fixture of DDIC) writeFileSync(join(dir, 'src', `${fixture.name}.tabl.xml`), tabl(fixture));
writeFileSync(join(dir, 'src', 'tzntstmpl.doma.xml'), TZNTSTMPL);

found.forEach((ex, i) => {
  const name = `zcl_docs_example_${String(i + 1).padStart(2, '0')}`;
  origin.set(name, ex.file);
  // the class name in the page is whatever the page chose - rename it to the
  // file it is written into, so several examples compile side by side and
  // abaplint's global_class (definition name == filename) holds
  const declared = /CLASS\s+(\S+)\s+DEFINITION/i.exec(ex.code)[1];
  const code = ex.code.replaceAll(declared, name);
  writeFileSync(join(dir, 'src', `${name}.clas.abap`), code);
  writeFileSync(join(dir, 'src', `${name}.clas.xml`), sidecar(name));
});

writeFileSync(join(dir, 'abaplint.json'), JSON.stringify({
  global: { files: '/src/**/*.*' },
  dependencies: [
    { url: 'https://github.com/abap2UI5/abap2UI5', ...(REF ? { branch: REF } : {}), files: '/src/**/*.*' },
    // the SAP standard API an example may implement (if_http_extension and
    // friends); same mirror abap2UI5/samples-stack lints against
    { url: 'https://github.com/abapedia/steampunk-2305-api', folder: '/deps', files: '/src/**/*.*' },
  ],
  syntax: { version: 'v750', errorNamespace: '^(Z|Y)' },
  /* WITHOUT THIS BLOCK abaplint runs NO RULES.
   *
   * It still walks every file and still prints "0 issue(s) found, N file(s)
   * analyzed", which reads exactly like a pass - and this gate believed it for
   * as long as it has existed. Nine examples on nine pages carried an
   * unbalanced parenthesis in their view chain, each one offered to the reader
   * with a Run button, and the gate whose whole job is "does the class compile
   * against the framework at all" said nothing about any of them.
   *
   * The three rules are the compile ones the sample repositories run (the
   * shared app rule set in abap2UI5/abap2UI5 `.github/abaplint/app-rules.json`
   * enables all three). Deliberately no style rules here: an example is
   * written to be READ, and it is trimmed and indented for a page rather than
   * for a package. What it must do is compile.
   *
   * That line was drawn with the whole 188-rule sample set run over these
   * examples once, rather than by taste. Everything else it reports is either
   * an artefact of this harness - `identical_descriptions` and `object_naming`
   * both fire on the `zcl_docs_example_NN` rename above, 69 times - or a
   * teaching choice: `commented_code` is how half these pages explain
   * themselves, `check_subrc` would put four lines of error handling into a
   * three-line SELECT example, `unused_variables` names the `DATA(lv_val) =
   * 1 / 0.` whose whole purpose is to not be used, and `definitions_top`,
   * `short_case` and `align_type_expressions` are about packages, not pages. */
  rules: {
    parser_error: true,
    check_syntax: true,
    unknown_types: true,
  },
}, null, 2));

writeFileSync(join(dir, 'abap2ui5lint.jsonc'), JSON.stringify({
  paths: ['src'],
  // the floor the documentation targets, and abap2UI5's own
  ui5: '1.71',
  distribution: 'openui5',
  /* The render gate needs a browser and ~118 MB of UI5 sources; the property
   * gate is what decides whether an example names API that exists, which is
   * the drift this check is for.
   *
   * It was run over these examples once, by hand, on 2026-09-04 - set
   * `render: true` here and point the CLI at the `--keep` directory - and the
   * answer is why it stays off rather than merely being expensive. Five of the
   * 69 fail, and all five for the same reason: the harness serves plain
   * OpenUI5, which ships neither abap2UI5's own custom controls
   * (`z2ui5/cc/CameraPicture`, `Geolocation`, `FileUploader` - the camera,
   * geolocation and upload pages) nor SAPUI5's XML-templating extension
   * (`xml_templating.md`). Turning the gate on would fail five correct pages
   * for having nothing to do with them.
   *
   * The run was worth making anyway: a sixth failure was real, and it was the
   * linter's. `cookbook/model/expression_binding.md` writes a UI5 type binding
   * across two lines with `|\n|`, the resolver reduced that to the letter `n`,
   * and UI5 answered "SyntaxError: Expected ':' instead of 'p'" - a broken
   * view reported against an example that runs. Fixed upstream in
   * abap2UI5/linter#97; there is nothing to change here. */
  render: false,
  failOn: 'warning',
}, null, 2));

console.log(`check-examples: ${found.length} view-building class example(s) from ${new Set(found.map((f) => f.file)).size} page(s)`);
console.log(REF
  ? `             compiled against abap2UI5 ${REF}${process.env.A2UI5_REF ? ' (A2UI5_REF)' : ' — the framework branch this site tracks'}`
  : '             compiled against abap2UI5 main — the three places naming the release DISAGREE,\n'
    + '             so there is no release to pin to. Run npm run check:version.');
for (const [name, file] of origin) console.log(`  ${name}  <-  ${file}`);
if (pending.length) {
  console.log(`\nnot checked yet: ${pending.length} example(s) on ${pendingPages.size} page(s) still`);
  console.log('carrying the previous-view-builder banner. Migrating a page removes its');
  console.log('banner and brings its examples in here — the number only goes down.');
}

let failed = false;
const run = (label, cmd, args) => {
  console.log(`\n--- ${label}`);
  try {
    execFileSync(cmd, args, { cwd: dir, stdio: 'inherit' });
  } catch {
    failed = true;
  }
};

const bin = (name) => join(ROOT, 'node_modules', '.bin', name);
run('abaplint (does it compile)', bin('abaplint'), ['abaplint.json']);
run('abap2ui5lint (does the view name real API)', bin('abap2ui5lint'), []);

if (KEEP) console.log(`\nkept: ${dir}`);
else rmSync(dir, { recursive: true, force: true });

if (failed) {
  console.error('\ncheck-examples: an example does not hold up. Fix the page, not this script —');
  console.error('a documentation example that does not compile is the defect it looks like.');
  process.exit(1);
}
console.log(`\ncheck-examples: every view-building example compiles and names API that exists${REF ? ` in abap2UI5 ${REF}` : ''}.`);
if (skipped.length) {
  const pages = [...new Set(skipped)];
  console.log(
    `             ${skipped.length} example(s) on ${pages.length} page(s) need a CDS entity, a behavior`
    + ' definition or a HANA database to compile and were not built:',
  );
  for (const page of pages) console.log(`               ${page}`);
}
