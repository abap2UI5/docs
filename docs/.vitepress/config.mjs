import { defineConfig } from "vitepress";
import { playgroundButton } from "./playground.mjs";
import { tableScroll, codeTitle } from "./markup.mjs";

// Where the site is actually served from. Link previews (LinkedIn, Slack,
// WhatsApp, X) only accept ABSOLUTE urls in og:image / og:url — a relative
// "/docs/og-image.png" is silently dropped and the preview falls back to the
// grey placeholder card.
const SITE_URL = "https://abap2ui5.github.io/docs";
// 1200x630 — the ratio LinkedIn renders as a large card. Anything narrower
// than 1200px is shown as a small square thumbnail instead.
const OG_IMAGE = `${SITE_URL}/og-image.png`;

// https://vitepress.dev/reference/site-config
export default defineConfig({
  // A Run button under every fenced example the playground can actually
  // start. Which ones those are is decided in ./playground.mjs.
  markdown: {
    // Order matters: `codeTitle` wraps whatever the fence renderer before it
    // produced, so the Run button ends up INSIDE the titled block rather than
    // beside it.
    config: (md) => {
      tableScroll(md);
      playgroundButton(md);
      codeTitle(md);
      // Keep tool links inside the current tab and bypass the docs router.
      const renderLink = md.renderer.rules.link_open;
      md.renderer.rules.link_open = (tokens, index, ...args) => {
        const link = tokens[index];
        const href = link.attrGet("href") || "";
        if (/^https:\/\/abap2ui5\.github\.io\/browser-(playground|layout-editor)\//.test(href)
            && !link.attrGet("target") && link.attrIndex("download") < 0) {
          link.attrSet("target", "_self");
        }
        return renderLink(tokens, index, ...args);
      };
    },
  },
  lastUpdated: {
    text: "Updated at",
    formatOptions: {
      dateStyle: "full",
      timeStyle: "medium",
    },
  },
  base: "/docs/", // Set your base URL here
  /* `docs/public/` is the raw markdown of this manual — one .md per page, for
   * an agent following llms.txt — and VitePress copies it to the root of the
   * site, which is where llms.txt points (/docs/cookbook/model/trees.md).
   *
   * It was ALSO being globbed as source, because srcDir is `docs/` and nothing
   * said otherwise. So every page of the manual was rendered a second time, as
   * a full themed page at /docs/public/cookbook/model/trees.html: 165 files
   * nothing links to, nothing indexes (generate-search.mjs walks the real
   * pages) and no sidebar names — which is how they were found, being the only
   * pages on the site whose crumb line could say nothing but "Documentation".
   * The raw markdown is unaffected: publicDir copies the files regardless of
   * whether they are also treated as pages. */
  srcExclude: ["public/**"],
  // /docs/sitemap.xml, one entry per page: the root's robots.txt
  // (abap2UI5/abap2UI5.github.io) names it next to the sister sites' ones.
  // The trailing slash matters: the sitemap resolves each page against this
  // as a URL, and without it the /docs/ segment is dropped from every entry.
  sitemap: { hostname: `${SITE_URL}/` },
  head: [
    ["link", { rel: "shortcut icon", href: "/docs/favicon.ico" }],
    [
      "link",
      { rel: "apple-touch-icon", sizes: "180x180", href: "/docs/apple-touch-icon.png" },
    ],
    // THE TYPE. One file, from this origin, and preloaded because it is what
    // the first line of every page is set in — a `@font-face` is only
    // discovered once the stylesheet has been parsed, which is a round trip
    // later than it needs to be. The italic is not preloaded: it is fetched by
    // the pages that have any, and most have none.
    //
    // Self-hosted, not requested from a font CDN. Montserrat and Fira Code
    // used to be asked for here and were applied by nothing — no rule in
    // theme/style.css, or anywhere else, ever named either one — so the site
    // paid for two stylesheets and four font files it never showed a glyph
    // from. What is below is the opposite case: one face, named by every rule
    // on the site, and the reader's own stack behind it if it never arrives.
    [
      "link",
      {
        rel: "preload",
        href: "/docs/fonts/inter-roman-latin.woff2",
        as: "font",
        type: "font/woff2",
        crossorigin: "",
      },
    ],
    //
    // Font Awesome went the same way, one release later. It was loaded on
    // EVERY page of the site — a render-blocking stylesheet plus the webfont
    // behind whichever glyph was used — to draw four icons: the three on the
    // home page's feature cards and one GitHub mark on configuration/
    // launchpad. All four are inline SVG now, in the markdown that shows
    // them, next to the marks in the home page's second row of cards that
    // were already drawn that way. The argument is the one written over
    // those: an icon that is an empty square until a stylesheet from a CDN
    // arrives is worse than one that never needed it — and on a blocked or
    // slow CDN the feature icons did not degrade to a square, they were
    // simply not there. Adding an icon means adding an `<svg>`, not a class.
    // Link preview card — the per-page og:title, og:description and og:url are
    // added in transformPageData below.
    ["meta", { property: "og:type", content: "website" }],
    ["meta", { property: "og:site_name", content: "abap2UI5" }],
    ["meta", { property: "og:image", content: OG_IMAGE }],
    ["meta", { property: "og:image:type", content: "image/png" }],
    ["meta", { property: "og:image:width", content: "1200" }],
    ["meta", { property: "og:image:height", content: "630" }],
    [
      "meta",
      {
        property: "og:image:alt",
        content: "abap2UI5 — Build UI5 Apps Purely in ABAP",
      },
    ],
    ["meta", { name: "twitter:card", content: "summary_large_image" }],
    ["meta", { name: "twitter:image", content: OG_IMAGE }],
    // The map of the manual for a reader that is a program. An assistant that
    // arrives on a cookbook page from a web search follows what the page
    // links and never guesses /docs/llms.txt (measured 2026-11-30: eleven
    // pages read, the map not once). The page's own markdown twin is added in
    // transformPageData below; the foot carries the same address as a link.
    [
      "link",
      {
        rel: "alternate",
        type: "text/plain",
        title: "llms.txt - this manual for AI assistants",
        href: "/docs/llms.txt",
      },
    ],
  ],
  title: "abap2UI5",
  description: "Build UI5 Apps Purely in ABAP",
  // Every page gets its own og:title / og:description / og:url, so a shared
  // link shows the page it points at instead of the site front page.
  transformPageData(pageData) {
    const url = `${SITE_URL}/${pageData.relativePath}`
      .replace(/index\.md$/, "")
      .replace(/\.md$/, ".html");
    // `||`, not `??`: a page without frontmatter carries an EMPTY STRING here,
    // not undefined, and an empty og:description is what a preview card shows
    // as a blank line.
    const pageTitle = pageData.frontmatter.title || pageData.title;
    const title =
      pageData.relativePath === "index.md" || !pageTitle
        ? "abap2UI5 — Build UI5 Apps Purely in ABAP"
        : `${pageTitle} | abap2UI5`;
    const description =
      pageData.frontmatter.description ||
      pageData.description ||
      "Build UI5 Apps Purely in ABAP";

    pageData.frontmatter.head ??= [];
    pageData.frontmatter.head.push(
      ["link", { rel: "canonical", href: url }],
      ["meta", { property: "og:url", content: url }],
      ["meta", { property: "og:title", content: title }],
      ["meta", { property: "og:description", content: description }],
      ["meta", { name: "twitter:title", content: title }],
      ["meta", { name: "twitter:description", content: description }],
    );
    // the page as raw markdown, which generate-llms.mjs writes next to it -
    // for every page of the sidebar, so not for the front door
    if (pageData.relativePath !== "index.md") {
      pageData.frontmatter.head.push([
        "link",
        {
          rel: "alternate",
          type: "text/markdown",
          href: `${SITE_URL}/${pageData.relativePath}`,
        },
      ]);
    }
  },
  themeConfig: {
    // https://vitepress.dev/reference/default-theme-config
    //
    // THE DEFAULT THEME'S BAR, AS EVERY VITEPRESS SITE HAS IT: the logo and
    // the name on the left, the search, the sections of the manual, the
    // version, the light/dark switch and the two marks. Nothing of our own:
    // a developer who has used one VitePress site knows where everything is.
    logo: "/logo.png",
    siteTitle: "abap2UI5",
    // The logo leads to the abap2UI5 home page, like the logo on every other
    // abap2UI5 site (CONVENTION.md in abap2UI5/abap2UI5.github.io). Another
    // deployment on the same origin, hence target _self (check:cross-site).
    logoLink: { link: "https://abap2ui5.github.io/", target: "_self" },
    // The 404, the one page every dead address ends on - an old search result,
    // a blog from 2023, an assistant answering from either. VitePress's own
    // quote said nothing; this one says the API moved and where the current
    // one is written down, with the addresses spelled out so a reader that
    // only gets the HTML (an assistant's fetch) has them too. Text only: the
    // default theme renders `quote` as plain text.
    notFound: {
      title: "PAGE NOT FOUND",
      quote:
        "This address moved or no longer exists. Building an abap2UI5 app, maybe with an AI assistant? "
        + "The API changed in releases 1.143 to 1.151 - z2ui5_cl_xml_view, _bind_edit and view_model_update are gone - "
        + "so start from the current pages: https://abap2ui5.github.io/docs/get_started/ai.html (Developing with AI, "
        + "with the MCP server) and https://abap2ui5.github.io/docs/llms.txt (the whole manual, for machines).",
      linkText: "Go to the manual",
    },
    // The family's foot (CONVENTION.md section 5 in abap2UI5/abap2UI5.github.io):
    // the same line as the home page, the licence and About - and, on this
    // site only, the map for AI assistants (maintainer's decision,
    // 2026-11-30): it is the one link an assistant that reads a page as HTML
    // can follow to llms.txt.
    footer: {
      message: `<a href="https://github.com/abap2UI5/abap2UI5/blob/main/LICENSE" target="_blank" rel="noopener">MIT licensed</a> · <a href="https://abap2ui5.github.io/about/" target="_self">About</a> · <a href="https://abap2ui5.github.io/docs/llms.txt" target="_self">llms.txt</a>`,
    },
    editLink: {
      pattern:
        "https://github.com/abap2UI5/docs/tree/main/docs/:path",
      text: "Edit this page on GitHub",
    },
    // VitePress's own search, over the pages of this manual. The samples have
    // their own search on their own site.
    search: {
      provider: "local",
      options: {
        miniSearch: {
          searchOptions: {
            // Both functions run in the browser: VitePress ships their source,
            // so they use nothing from outside their own body.
            //
            // The words of a question that decide nothing, and the UI5 names
            // the manual writes as two words. VitePress matches ANY word, so
            // "how do I install" listed what contains "how", "do" and "I".
            processTerm(term) {
              const word = term.toLowerCase();
              const stop = " a an and are as at be by can do for from has have how i in into is it its my need of on or that the this to use using what when where which who why will with you your ";
              if (stop.includes(` ${word} `)) return null;
              const spelled = { messagebox: ["message", "box"], messagetoast: ["message", "toast"], valuehelp: ["value", "help"] };
              // Array.isArray, because spelled["constructor"] is a function
              return Array.isArray(spelled[word]) ? spelled[word] : word;
            },
                        // The product's own name is on every page and says little beside
            // another word; alone it still finds something.
            boostTerm(term) {
              return term === "abap2ui5" ? 0.05 : 1;
            },
            // Release history and link lists come after the page that explains.
            // Not deprecations: its entries answer a search for an old name.
            boostDocument(id) {
              if (/\/resources\/(changelog|whats_new)/.test(id)) return 0.3;
              if (/#(working-samples|related|next-steps|see-also)$/.test(id)) return 0.5;
              return 1;
            },
          },
        },
      },
    },
    // The sections of the manual, each opening its part of the sidebar, and
    // the released version with what belongs to it. The version is what
    // check:version reads (scripts/lib/release.mjs).
    nav: [
      { text: "Guide", link: "/get_started/about", activeMatch: "^/(get_started|configuration|advanced|integration|technical)/" },
      { text: "Tutorial", link: "/tutorials/", activeMatch: "^/tutorials/" },
      { text: "Cookbook", link: "/cookbook/", activeMatch: "^/cookbook/" },
      { text: "API", link: "/resources/api", activeMatch: "^/resources/" },
      {
        text: "1.153.0",
        items: [
          { text: "Release notes", link: "/resources/changelog" },
          { text: "Support", link: "/resources/support" },
          { text: "Contribute", link: "/resources/contribution" },
          { text: "Sponsor", link: "/resources/sponsor" },
        ],
      },
    ],
    sidebar: [
      {
        // A SEQUENCE, AND IT READS AS ONE. What it is, install it, see one app
        // run, then the assistant - in the order a newcomer meets them. It
        // used to be five entries with a "Quickstart" group in the middle and
        // a "What's Next?" page at the end that repeated this sidebar; the
        // group is gone (its two pages stand in the row) and so is the page
        // (its links live at the end of Hello World, where a reader who has
        // just seen an app run is actually asking the question). The label
        // of every entry is the page's own H1, which
        // test/sidebar-titles.test.mjs holds for the whole menu.
        text: "Getting Started",
        link: "/get_started/about",
        collapsed: true,
        items: [
          { text: "In a Nutshell", link: "/get_started/about" }, // sidebar
          { text: "Quickstart", link: "/get_started/quickstart" },
          { text: "Hello World", link: "/get_started/hello_world" },
          { text: "Developing with AI", link: "/get_started/ai" },
          { text: "Prompts to Try", link: "/get_started/prompts" },
          { text: "Glossary", link: "/get_started/glossary" },
        ],
      },
      {
        // Between Getting Started and the Cookbook on purpose: a tutorial is
        // read after the framework is installed and before the reference
        // chapters, and that is the order the three sections stand in.
        text: "Tutorial",
        link: "/tutorials/",
        collapsed: true,
        // The section's own row opens the tutorial's index page. Under it
        // two groups: the twelve steps, and the Everyday Work guides. The
        // steps stood directly under the section while they were its only
        // content (a "Walkthrough" group that held everything was two rows
        // for one tutorial); with the guides beside them, each half gets its
        // own collapsible group so the section opens on two rows, not
        // thirteen.
        items: [
          {
            text: "Walkthrough",
            collapsed: true,
            items: [
              { text: "1. The App Class", link: "/tutorials/step-1" },
              { text: "2. A First View", link: "/tutorials/step-2" },
              { text: "3. Events", link: "/tutorials/step-3" },
              { text: "4. Data Binding", link: "/tutorials/step-4" },
              { text: "5. List Binding", link: "/tutorials/step-5" },
              { text: "6. Row Events", link: "/tutorials/step-6" },
              { text: "7. Popups", link: "/tutorials/step-7" },
              { text: "8. Selection Screen", link: "/tutorials/step-8" },
              { text: "9. Tables", link: "/tutorials/step-9" },
              { text: "10. App Structure", link: "/tutorials/step-10" },
              { text: "11. To Production", link: "/tutorials/step-11" },
              { text: "12. Unit Tests", link: "/tutorials/step-12" },
            ],
          },
          {
            // The second half of the section: the steps teach one concept
            // each, a guide here is a whole job from a real project, built
            // from several cookbook chapters and backed by an installable
            // sample. A group of its own under the Tutorial rather than a
            // section in the bar - it is learning by building, like the
            // steps, and the bar keeps its four sections. The row opens the
            // index, which says what the guides are and lists them.
            text: "Everyday Work",
            link: "/tutorials/everyday/",
            collapsed: true,
            items: [
              // the guides that need no RAP business object first, as the index lists them
              { text: "Report and Export", link: "/tutorials/everyday/report_export" },
              { text: "Send by Mail", link: "/tutorials/everyday/send_by_mail" },
              { text: "Print Forms as PDF", link: "/tutorials/everyday/print_forms" },
              { text: "Excel Import into RAP", link: "/tutorials/everyday/excel_import_rap" },
              { text: "Mass Change", link: "/tutorials/everyday/mass_change" },
              { text: "Approval Worklist", link: "/tutorials/everyday/approval_worklist" },
              { text: "Concurrent Editing", link: "/tutorials/everyday/concurrent_editing" },
              { text: "File Attachments", link: "/tutorials/everyday/file_attachments" },
              { text: "React to Changes", link: "/tutorials/everyday/react_to_changes" },
            ],
          },
          {
            // For the reader who writes reports and ALVs today. The two pages
            // stood under Advanced Topics > Releases, Stacks, where that
            // reader never looked; their addresses are unchanged.
            text: "Coming from Classic Reports",
            collapsed: true,
            items: [
              // an app written as a report: the short way in for new code
              { text: "Apps Written Like Reports", link: "/advanced/report_style" },
              // a classic report taken to ABAP Cloud with the abap-cloud-gui add-on
              { text: "Migrating Classic Reports", link: "/advanced/report_migration" },
            ],
          },
        ],
      },
      {
        // An index page again, for DISCOVERY rather than lookup. It was
        // taken out once, with reason: a reader looking a recipe up has this
        // sidebar, and a map page in front of it restated the menu they were
        // already reading. So the section opened on its first chapter, the
        // Cheat Sheet - and a first visit landed on a page whose opening line
        // says it is a checklist, not an introduction. The index is that
        // introduction: one row per group with what it covers and where it
        // starts, and the sheet named as the page to keep open. Lookup still
        // goes straight to the rows below; the row above them opens the map.
        text: "Cookbook",
        link: "/cookbook/",
        collapsed: true,
        items: [
          // The sheet you keep open while working - first, because this is
          // the section a reader who is looking something up opens, and the
          // sheet is the shortest answer to most of what they look up. It
          // stood under Tutorial for a while; its URL always said cookbook,
          // and the tutorial's index links it.
          { text: "Cheat Sheet", link: "/cookbook/cheat_sheet" },
          {
            text: "View",
            link: "/cookbook/view/definition",
            collapsed: true,
            items: [
              { text: "Building a View", link: "/cookbook/view/definition" },
              { text: "Nested Views", link: "/cookbook/view/nested_views" },
              { text: "XML Templating", link: "/cookbook/view/xml_templating" },
              // what the controls bring, what the view has to say, what nobody has tested
              { text: "Accessibility", link: "/cookbook/view/accessibility" },
            ],
          },
          {
            text: "Model",
            link: "/cookbook/model/binding",
            collapsed: true,
            items: [
              {
                text: "Binding",
                link: "/cookbook/model/binding",
                items: [
                  { text: "Expression Binding", link: "/cookbook/model/expression_binding" },
                  { text: "Formatter", link: "/cookbook/model/formatter" },
                ],
              },
              { text: "Tables", link: "/cookbook/model/tables" },
              { text: "Trees", link: "/cookbook/model/trees" },
              { text: "Device Model", link: "/cookbook/model/device_model" },
              { text: "More than 100 Rows", link: "/cookbook/model/size_limit" },
              // a table too large to send whole: the browser gets a window of it
            ],
          },
          {
            text: "Event, Navigation",
            link: "/cookbook/event_navigation/life_cycle",
            collapsed: true,
            items: [
              { text: "App Structure: init, navigated, event", link: "/cookbook/event_navigation/life_cycle" },
              {
                text: "Event",
                link: "/cookbook/event_navigation/backend",
                items: [
                  { text: "Handling Events in ABAP", link: "/cookbook/event_navigation/backend" },
                  { text: "Frontend Actions", link: "/cookbook/event_navigation/frontend" },
                ],
              },
              {
                text: "Navigation",
                link: "/cookbook/event_navigation/navigation/inner_app",
                items: [
                  { text: "Navigating Between Apps", link: "/cookbook/event_navigation/navigation/inner_app" },
                  { text: "Launchpad Navigation", link: "/cookbook/event_navigation/navigation/cross_app" },
                  { text: "URL Hash and Routing", link: "/cookbook/event_navigation/navigation/hash" },
                  { text: "App State, Share, Bookmark", link: "/cookbook/event_navigation/navigation/app_state" },
                ],
              },
              { text: "Errors and Exceptions", link: "/cookbook/event_navigation/exception" },
            ],
          },
          {
            text: "Popup, Popover",
            link: "/cookbook/popup_popover/popup",
            collapsed: true,
            items: [
              { text: "Popup", link: "/cookbook/popup_popover/popup" },
              { text: "Popover", link: "/cookbook/popup_popover/popover" },
            ],
          },
          {
            text: "Translation, Messages",
            link: "/cookbook/translation_messages/message",
            collapsed: true,
            items: [
              { text: "Message", link: "/cookbook/translation_messages/message" },
              { text: "Logging", link: "/cookbook/translation_messages/logging" },
              { text: "Translation", link: "/cookbook/translation_messages/translation_i18n" },
            ],
          },
          {
            text: "Browser Interaction",
            link: "/cookbook/browser_interaction/title",
            collapsed: true,
            items: [
              { text: "Title", link: "/cookbook/browser_interaction/title" },
              { text: "Focus", link: "/cookbook/browser_interaction/focus" },
              { text: "Scrolling", link: "/cookbook/browser_interaction/scrolling" },
              { text: "Timer", link: "/cookbook/browser_interaction/timer" },
              { text: "Clipboard", link: "/cookbook/browser_interaction/clipboard" },
              { text: "URL Handling", link: "/cookbook/browser_interaction/url_handling" },
              { text: "Soft Keyboard", link: "/cookbook/browser_interaction/soft_keyboard" },
              { text: "Keyboard Shortcuts", link: "/cookbook/browser_interaction/keyboard_shortcuts" },
            ],
          },
          {
            text: "Device Capabilities",
            link: "/cookbook/device_capabilities/info",
            collapsed: true,
            items: [
              { text: "Frontend Info", link: "/cookbook/device_capabilities/info" },
              { text: "Camera", link: "/cookbook/device_capabilities/camera" },
              {
                text: "Geolocation",
                link: "/cookbook/device_capabilities/geolocation",
              },
              {
                text: "Barcode Scanning",
                link: "/cookbook/device_capabilities/barcode_scanning",
              },
              { text: "Audio", link: "/cookbook/device_capabilities/audio" },
              {
                text: "Upload, Download",
                link: "/cookbook/device_capabilities/upload_download",
                items: [
                  { text: "PDF", link: "/cookbook/device_capabilities/pdf" },
                  { text: "Spreadsheet", link: "/cookbook/device_capabilities/spreadsheet" },
                ],
              },
            ],
          },
          {
            text: "State, Connectivity",
            link: "/cookbook/expert_more/lock",
            collapsed: true,
            items: [
              { text: "Lock", link: "/cookbook/expert_more/lock" },
              { text: "Lock: Full Source", link: "/cookbook/expert_more/lock_sources" },
              { text: "Statefulness", link: "/cookbook/expert_more/statefulness" },
              { text: "WebSocket", link: "/cookbook/expert_more/websocket" },
              { text: "OData", link: "/cookbook/expert_more/odata" },
              { text: "Smart Controls", link: "/cookbook/expert_more/smart_controls" },
            ],
          },
          // Three chapters that sat behind a collapsible called "More Topics"
          // until now. The name said nothing, and the click it cost fell on
          // Troubleshooting - one of the most-searched pages here, three
          // levels deep behind a label that did not name it. Deprecations
          // left with the group: it is one page and it has a home under
          // Resources, and an entry standing twice in one sidebar makes its
          // own search results ambiguous.
          {
            text: "EML, CDS, SQL",
            link: "/cookbook/eml_cds_sql/rap",
            collapsed: true,
            items: [
              { text: "RAP", link: "/cookbook/eml_cds_sql/rap" },
              { text: "EML", link: "/cookbook/eml_cds_sql/eml" },
              { text: "Draft Handling", link: "/cookbook/eml_cds_sql/draft_handling" },
              { text: "RAP Draft: The Full Edit Screen", link: "/cookbook/eml_cds_sql/draft_edit_screen" },
              { text: "CDS", link: "/cookbook/eml_cds_sql/cds" },
              { text: "ABAP SQL", link: "/cookbook/eml_cds_sql/abap_sql" },
            ],
          },
          {
            text: "Patterns, Helpers",
            collapsed: true,
            items: [
              { text: "Snippets", link: "/cookbook/expert_more/snippets" },
              { text: "Value Help", link: "/cookbook/expert_more/value_help" },
              { text: "Demo Output", link: "/cookbook/expert_more/demo_output" },
              { text: "E-Mail", link: "/cookbook/expert_more/email" },
              { text: "Fuzzy Search", link: "/cookbook/eml_cds_sql/fuzzy_search" },
            ],
          },
          // Troubleshooting is one page now that Debugging stands where its
          // URL says it lives (Configuration), so the page stands in the row
          // rather than alone in a group of one.
          { text: "Common Failures", link: "/cookbook/troubleshooting/common_failures" },
        ],
      },
      {
        // A SECTION OPENS ON ITS FIRST ENTRY. This one opened on Setup while
        // Installation stood first in the list, Advanced opened on
        // Downporting, and a reader who pressed a heading landed somewhere
        // the list under it did not say. Every section link is now the first
        // page under it, and test/sidebar-titles.test.mjs holds it.
        text: "Configuration",
        link: "/configuration/productive_usage",
        collapsed: true,
        items: [
          // The file keeps its name - the URL has been public for years - and
          // the page says what it is about: not how to install the framework
          // (that is the Quickstart) but where the endpoint lives per system.
          // first on purpose: it is the page a Basis admin needs before go-live,
          // and it links every other page of the chapter
          { text: "Go-Live Checklist", link: "/configuration/productive_usage" },
          { text: "Deployment Scenarios", link: "/configuration/installation" },
          // the same installation in the registered namespace: its own
          // branches and the namespace entry in SE03 before the pull
          { text: "Namespace /Z2UI5/", link: "/configuration/namespace" },
          // The two ABAP Cloud pages stand directly under Deployment
          // Scenarios, which sends a reader to them: where to install comes
          // before how to configure. They stood last, after Logout and
          // Debugging, where a reader on a cloud system met every on-premise
          // page first. ABAP Cloud says what differs on BTP ABAP Environment
          // and S/4 Public Cloud and links the detailed pages; S/4 Public
          // Cloud holds the steps. (The Launchpad, Work Zone and Mobile Start
          // are under Integration; their URLs stayed.)
          { text: "ABAP Cloud", link: "/configuration/abap_cloud" },
          { text: "S/4 Public Cloud", link: "/configuration/s4_public_cloud" },
          {
            text: "Setup",
            link: "/configuration/setup",
            collapsed: true,
            items: [
              { text: "Theme", link: "/configuration/setup/theme" },
              { text: "Bootstrapping", link: "/configuration/setup/ui5_bootstrapping" },
              { text: "Bootstrap Attributes", link: "/configuration/setup/bootstrap_attributes" },
              { text: "Style / CSS", link: "/configuration/setup/style_css" },
              { text: "Logon Language", link: "/configuration/setup/logon_language" },
            ],
          },
          { text: "Security", link: "/configuration/security" },
          { text: "Authorization", link: "/configuration/authorization" },
          { text: "Performance", link: "/configuration/performance" },
          // What the installation logs about its apps: the roundtrip monitor
          // seam and the Admin Cockpit add-on built on it. Next to
          // Performance because a slow p95 is where a reader of one page
          // goes looking for the other.
          { text: "Monitoring", link: "/configuration/monitoring" },
          { text: "UI5 Versions", link: "/configuration/ui5_versions" },
          // The operations pages behind it, in the order a Basis team meets
          // them: what a release is and how to move, what travels, what to
          // watch, how much it costs in work processes and table rows.
          { text: "Versioning, Upgrade", link: "/configuration/versioning" },
          { text: "Transport, Landscape", link: "/configuration/transport" },
          { text: "Basis Runbook", link: "/configuration/runbook" },
          { text: "Sizing", link: "/configuration/sizing" },
          { text: "Logout", link: "/configuration/logout" },
          { text: "Debugging", link: "/configuration/debugging" },
        ],
      },
      {
        text: "Advanced Topics",
        // The section's own page: one row per group below, with what it
        // covers and its first page. It opened on User Exits, the first leaf
        // of the first group, which told a reader nothing about the other
        // four groups.
        link: "/advanced/",
        collapsed: true,
        items: [
          // Twelve entries in a flat list until now, of four different kinds:
          // what you can build with it, where you can run it, what it talks
          // to, and what you extend. Grouped by that, the section is seven
          // entries and Technical Insight - the last of them - is visible
          // without scrolling, which it was not when it was the twelfth.
          //
          // Use Cases is gone from this section: it was converted into the
          // Insights (now a site of its own) - the clean core levels and the
          // wrapper, on-stack against side-by-side, and one app serving many
          // systems - and the page it used to be is in the git history.
          //
          // Add-ons stood next to it and is now under Resources. Every other
          // page in this section teaches something you do to your own app -
          // downport it, run it off-stack, extend it, wire it to something.
          // Add-ons teaches nothing: it is a list of what other people
          // published, so it reads as a resource. The pages that need it still
          // link it by name.
          {
            text: "Extensibility",
            collapsed: true,
            items: [
              {
                text: "User Exits",
                link: "/advanced/extensibility/user_exits",
              },
              { text: "Frontend", link: "/advanced/extensibility/frontend" },
              {
                text: "Custom Controls",
                link: "/advanced/extensibility/custom_control",
              },
            ],
          },
          {
            // EVERY PLACE AN APP CAN APPEAR outside its own browser tab, in
            // one group: the SAP entry points, the phone, Microsoft 365, other
            // systems and AI agents. They stood in three places once - the
            // Launchpad, Work Zone and Mobile Start under Configuration, the
            // connectors and the embed control under Advanced Topics - then in
            // a top-level section of their own, and now in this group. The
            // pages kept their URLs; only the menu moved. The group opens on its
            // own overview, which is that list.
            text: "Integration",
            link: "/integration/",
            collapsed: true,
            items: [
              {
                text: "SAP",
                collapsed: true,
                items: [
                  { text: "Fiori Launchpad", link: "/configuration/launchpad" },
                  { text: "Build Work Zone", link: "/configuration/btp" },
                  { text: "Fiori Elements Integration", link: "/advanced/fiori" },
                ],
              },
              {
                text: "Mobile",
                collapsed: true,
                items: [
                  { text: "Mobile Start", link: "/configuration/mobile_start" },
                  { text: "Native Mobile Shell", link: "/integration/mobile_shell" },
                ],
              },
              {
                text: "Microsoft 365",
                collapsed: true,
                items: [
                  { text: "Microsoft Teams", link: "/integration/teams" },
                  { text: "Excel Add-in", link: "/integration/excel" },
                ],
              },
              {
                // What the app talks to on the outside: another ABAP system, and
                // an AI agent over MCP - in the sandbox, from VS Code, or as an
                // endpoint in the system.
                text: "Systems, Agents",
                collapsed: true,
                items: [
                  { text: "RFC Connector", link: "/advanced/rfc" },
                  { text: "HTTP Connector", link: "/advanced/http" },
                  { text: "Agent-Operable Apps", link: "/advanced/agents" },
                  { text: "SAP Joule", link: "/integration/joule" },
                ],
              },
            ],
          },
          {
            // Where it runs: an older release, a renamed namespace, a system
            // the framework is not installed on, a UI5 runtime without the
            // legacy libraries. Every one of them is the same question -
            // will this work on MY system - asked about a different axis.
            text: "Releases, Stacks",
            collapsed: true,
            items: [
              { text: "Downporting", link: "/advanced/downporting" },
              { text: "Namespaces, Renaming", link: "/advanced/renaming" },
              { text: "Working Off-Stack", link: "/advanced/working_off_stack" },
              { text: "UI5 Legacy-Free", link: "/advanced/legacy_free" },
            ],
          },
          {
            // The machine you develop on, and the tools the project ships
            // for it - Tooling walks the whole loop in order, from the
            // playground to the agent runtime, and the three with a page of
            // their own are documented in full here, so their READMEs can
            // stay short and point at a page instead of growing a second
            // copy that drifts. Tooling moved here from Getting Started
            // (which editor, transpiler and client tools you develop WITH is
            // a question a newcomer does not have yet), and its file moved
            // with it, so the crumb line and the URL say the same thing.
            text: "Developer Setup",
            collapsed: true,
            items: [
              { text: "Tooling", link: "/advanced/tooling" },
              { text: "AI Setup: The Recommended Path", link: "/advanced/ai_path" },
              { text: "Agent Setup", link: "/advanced/agent_setup" },
              { text: "MCP Server", link: "/advanced/mcp_server" },
              { text: "VS Code Extension", link: "/advanced/vscode" },
              { text: "abap2UI5 linter", link: "/advanced/linter" },
              { text: "npm Packages", link: "/advanced/npm_packages" },
            ],
          },
          {
            // Every one of these is somebody else's project, which is what
            // this group is: the toolchain abap2UI5 stands on. Four have a
            // page of their own; abap-cleaner, open-abap, abapmerge and
            // abap2UI5-local were one paragraph each and are sections of the
            // overview, which is also where the group opens.
            text: "Toolchain",
            link: "/technical/tools/",
            collapsed: true,
            items: [
              { text: "abapGit", link: "/technical/tools/abapgit" },
              { text: "ajson", link: "/technical/tools/ajson" },
              { text: "S-RTTI", link: "/technical/tools/srtti" },
              { text: "abaplint", link: "/technical/tools/abaplint" },
            ],
          },
        ],
      },
      {
        text: "Resources",
        link: "/resources/api",
        collapsed: true,
        items: [
          // Generated from z2ui5_if_client at the pinned release by
          // scripts/generate-api-reference.mjs — the entry lives here rather
          // than in the Cookbook because it is a lookup destination, not a
          // reading path: the cookbook chapters explain, this page lists.
          { text: "Client API", link: "/resources/api" },
          { text: "Custom Control Reference", link: "/resources/controls" },
          // No "Sample Catalogues" entry here any more. A page that only
          // described the three catalogues put a stop between the reader and
          // the corpus, and had to be kept true about counts and facets it
          // did not own. The catalogue pages introduce themselves and link
          // one another; the home page opens the first of them directly, and
          // the cookbook links individual samples per chapter.
          //
          // Moved here from Advanced Topics: the ecosystem around the
          // framework rather than a technique to apply to your own app, and
          // it closes by asking the reader to add their project.
          { text: "Add-ons", link: "/resources/addons" },
          { text: "Release Notes", link: "/resources/changelog" },
          // The overview of the update to 1.151.0,
          // for users and add-on users: the actions first, then what is new.
          { text: "What Changed in November 2026", link: "/resources/whats_new_2026_11" },
          { text: "Deprecations", link: "/resources/deprecations" },
          {
            // The series of essays has a site of its own since 2026-10-31,
            // https://abap2ui5.github.io/docs-insights/ (abap2UI5/docs-insights) - one
            // row here instead of thirty-eight. Another deployment on this
            // origin, hence target _self (check:cross-site); the old
            // addresses under /advanced/insights/ are stubs in docs/public/
            // that point at the same essay there.
            text: "Insights",
            link: "https://abap2ui5.github.io/docs-insights/",
            target: "_self",
          },
          {
            // The project rather than the framework: what it costs, who to
            // ask, how to join in. Six entries that stood between the
            // reading destinations above and pushed them off the first
            // screen - and every one of them is already reachable twice
            // over, from the footer and the version menu. Collapsed, at the
            // bottom, where a reader goes looking for them on purpose.
            text: "Project",
            collapsed: true,
            items: [
              { text: "License", link: "/resources/license" },
              { text: "Support", link: "/resources/support" },
              // SIDEBAR copy — the nav bar has the same two entries verbatim,
              // further up under the version number. Search for this marker,
              // not for the text.
              { text: "Contribution", link: "/resources/contribution" }, // sidebar
              { text: "Sponsor", link: "/resources/sponsor" }, // sidebar
              // The logo, the favicon and the cover image, for anyone writing
              // about abap2UI5. The page existed and no sidebar linked it, so
              // the only way in was knowing the URL - which nobody looking for
              // a logo does. Found by scripts/generate-llms.mjs, which reports
              // a page in the tree that no sidebar navigates to.
              { text: "Logo & Brand", link: "/resources/logo" },
            ],
          },
        ],
      },
    ],
    outline: [2, 6],
    // Inline SVG rather than a named icon: a named one VitePress may fetch
    // from a CDN.
    socialLinks: [
      { icon: { svg: '<svg role="img" viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg"><path d="M12 .297c-6.63 0-12 5.373-12 12 0 5.303 3.438 9.8 8.205 11.385.6.113.82-.258.82-.577 0-.285-.01-1.04-.015-2.04-3.338.724-4.042-1.61-4.042-1.61C4.422 18.07 3.633 17.7 3.633 17.7c-1.087-.744.084-.729.084-.729 1.205.084 1.838 1.236 1.838 1.236 1.07 1.835 2.809 1.305 3.495.998.108-.776.417-1.305.76-1.605-2.665-.3-5.466-1.332-5.466-5.93 0-1.31.465-2.38 1.235-3.22-.135-.303-.54-1.523.105-3.176 0 0 1.005-.322 3.3 1.23.96-.267 1.98-.399 3-.405 1.02.006 2.04.138 3 .405 2.28-1.552 3.285-1.23 3.285-1.23.645 1.653.24 2.873.12 3.176.765.84 1.23 1.91 1.23 3.22 0 4.61-2.805 5.625-5.475 5.92.42.36.81 1.096.81 2.22 0 1.606-.015 2.896-.015 3.286 0 .315.21.69.825.57C20.565 22.092 24 17.592 24 12.297c0-6.627-5.373-12-12-12"/></svg>' }, link: "https://github.com/abap2UI5/abap2UI5", ariaLabel: "abap2UI5 on GitHub" },
      { icon: { svg: '<svg role="img" viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg"><path d="M20.447 20.452h-3.554v-5.569c0-1.328-.027-3.037-1.852-3.037-1.853 0-2.136 1.445-2.136 2.939v5.667H9.351V9h3.414v1.561h.046c.477-.9 1.637-1.85 3.37-1.85 3.601 0 4.267 2.37 4.267 5.455v6.286zM5.337 7.433c-1.144 0-2.063-.926-2.063-2.065 0-1.138.92-2.063 2.063-2.063 1.14 0 2.064.925 2.064 2.063 0 1.139-.925 2.065-2.064 2.065zm1.782 13.019H3.555V9h3.564v11.452zM22.225 0H1.771C.792 0 0 .774 0 1.729v20.542C0 23.227.792 24 1.771 24h20.451C23.2 24 24 23.227 24 22.271V1.729C24 .774 23.2 0 22.225 0z"/></svg>' }, link: "https://www.linkedin.com/company/abap2ui5/", ariaLabel: "abap2UI5 on LinkedIn" },
    ],
  },
});
