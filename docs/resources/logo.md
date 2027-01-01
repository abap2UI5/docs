---
outline: [2, 4]
description: The logo, the brand colors and the illustrations of the abap2UI5 project - every original file the project puts its name on, and what may be done with them.
---
# Logo & Brand

Everything the project signs — the documentation, the repositories, a talk
slide, a link shared on LinkedIn — uses the same red mark and the same three
animals. This page collects every asset the project puts its name on, the
colors behind them, and what may be done with them.

The files are the originals. Download them from the links rather than taking a
screenshot or a copy out of a slide deck: those drift in color and lose their
transparency.

## The Mark

The abap2UI5 mark: the wordmark set on two lines, tilted, knocked out of a red
circle. This is the primary asset — where only one image fits, use this one.

![The abap2UI5 mark: white wordmark on a red circle](/logo.png){width=200}

| | |
| --- | --- |
| File | [`logo.png`](/logo.png) |
| Size | 1064 × 1042, PNG, transparent background |
| Used by | the nav bar and the home page hero of this site |

The background is transparent, so the mark sits on whatever is behind it. On a
dark surface the white letters stay readable, because they are knocked out of
the red rather than printed on it.

## The Mark on White

The same mark with a white background baked in, for the places that cannot
handle transparency — an older presentation tool, a print shop, a chat client
that flattens a PNG onto black.

![The abap2UI5 mark on a white background](/logo_white_back.png){width=200}

| | |
| --- | --- |
| File | [`logo_white_back.png`](/logo_white_back.png) |
| Size | 1193 × 1081, PNG, opaque white background |

On a white surface use [the mark](#the-mark) as well: the opaque file shows
its edges as soon as the page is not white.

## Favicon

The mark at tab size, in the browser tab of this documentation. An abap2UI5
app sets its own tab icon with the `set_favicon` frontend event — see
[Title](/cookbook/browser_interaction/title).

![The abap2UI5 favicon](/favicon.png){width=64}

| | |
| --- | --- |
| File | <a href="/docs/favicon.ico"><code>favicon.ico</code></a>, <a href="/docs/favicon.png"><code>favicon.png</code></a>, <a href="/docs/apple-touch-icon.png"><code>apple-touch-icon.png</code></a> |
| Size | 16 / 32 / 48 in the `.ico`, 64 as PNG, 180 for a home screen |
| Used by | the `head` every page carries, from `docs/.vitepress/config.mjs` |

## Link Preview

What LinkedIn, Slack, WhatsApp and X show when a documentation link is shared:
the mark, the name and the one-line claim, on white. The size is 1200 × 630, the
ratio those platforms render as a large card and not as a thumbnail.

![The abap2UI5 link preview card](/og-image.png){width=480}

| | |
| --- | --- |
| File | [`og-image.png`](/og-image.png) |
| Size | 1200 × 630, PNG |
| Used by | the `og:image` every page of this site carries |

Every page shares this one image. The title and description under it are
per-page — `docs/.vitepress/config.mjs` writes the head of every page — so a
shared link names the page it points at.

## Code Cover

The project in three lines of ABAP: a `main` method that displays a message
box. A cover image where a mark alone says too little — an article header, a
slide, a repository social preview.

![Three lines of ABAP: a main method displaying a Hello World message box](/code_cover.png)

| | |
| --- | --- |
| File | [`code_cover.png`](/code_cover.png) |
| Size | 2278 × 830, PNG, transparent background |

## Profile Banners

The claim of the home page, set in the site's own face and the mark's red:
the cover image of the project's LinkedIn page and its Bluesky profile. Both
platforms lay the round profile picture over the lower left of the cover, so
the text sits to the right of it, centered in the space that remains.

Both carry a faint tint of the red behind the text, fading to white towards the
mark. LinkedIn puts every logo on a white tile with a few pixels of white around
it, and a tint under the tile shows it as a frame: the banner is white where the
tile sits and has color only where the text is. Bluesky crops the profile
picture to a circle with no tile and would not need the fade, but the two
profiles are meant to look alike.

![The LinkedIn cover: UI5 apps for ABAP, built by the team you already have](/banner_linkedin.png)

| | |
| --- | --- |
| File | [`banner_linkedin.png`](/banner_linkedin.png) |
| Size | 4512 × 764, PNG — four times the 1128 × 191 LinkedIn displays, so the text stays sharp once LinkedIn has scaled it down |
| Used by | the cover of [the project's LinkedIn page](https://www.linkedin.com/company/abap2ui5/) |

![The Bluesky banner: UI5 apps for ABAP, built by the team you already have](/banner_bluesky.png)

| | |
| --- | --- |
| File | [`banner_bluesky.png`](/banner_bluesky.png) |
| Size | 3000 × 1000, PNG — the 3:1 Bluesky asks for |
| Used by | the banner of [the project's Bluesky profile](https://bsky.app/profile/abap2ui5.bsky.social) |

## Mascots

Three animals accompany the project on posts, slides and covers. They are
drawings, not marks: they stand next to the logo, never in place of it. Each
one is a character; pick the one that fits what the picture is about.

Each animal comes in three files: a transparent PNG to use, a copy on white
for the places that cannot handle transparency, and the artwork as it was
drawn.

The drawings came on three reds of their own: `#C12E2B`, `#A62219` and, under
the JPEG noise, roughly `#F5011D`. The brand copies move that red onto
`#D03C4A`, the red of the mark: the flat fill of each drawing lands on it
exactly, shading and highlights become darker and lighter shades of it. Only
the red ink moved; the outlines and the sloth's cream fur are untouched.

The transparent copies are cut out along the drawing, not along its white:
only the white reachable from the border is removed. White inside the animal
stays: the wool, the monitor, the keyboard. The soft gray edge these drawings
carry is dropped rather than kept half-transparent, which would show as a gray
halo on every background that is not white.

### Sloth

The expert — and happy to show you, at length, how any of it works. The
laziness is pointed at the work, not at the question: rather than build the
thing the long way, the sloth goes looking for a shorter one.

![The abap2UI5 sloth, at a computer](/mascots/sloth_brand.png){width=200}

| | |
| --- | --- |
| Use | [`sloth_brand.png`](/mascots/sloth_brand.png) — 400 × 400, PNG, transparent |
| On white | [`sloth_brand_white_back.png`](/mascots/sloth_brand_white_back.png) |
| As drawn | [`sloth.jpg`](/mascots/sloth.jpg) — a JPEG, so it carries compression artifacts along the outline; the copies above are PNGs and add none of their own |
| Red | ≈ `#F5011D` → `#D03C4A` |

### Dinosaur

The old hand. Thirty years of ABAP, and a long memory of new things that were
going to change everything. Unimpressed by this one too, and not always wrong
about that.

![The abap2UI5 dinosaur](/mascots/dinosaur_brand.png){width=200}

| | |
| --- | --- |
| Use | [`dinosaur_brand.png`](/mascots/dinosaur_brand.png) — 400 × 400, PNG, transparent |
| On white | [`dinosaur_brand_white_back.png`](/mascots/dinosaur_brand_white_back.png) |
| As drawn | [`dinosaur.png`](/mascots/dinosaur.png) |
| Red | `#C12E2B` → `#D03C4A` |

### Sheep

The enthusiast. Tries every new thing the week it appears, follows every
tutorial to the end — and could not quite tell you afterwards how any of it
works.

![The abap2UI5 sheep](/mascots/sheep_brand.png){width=200}

| | |
| --- | --- |
| Use | [`sheep_brand.png`](/mascots/sheep_brand.png) — 400 × 400, PNG, transparent |
| On white | [`sheep_brand_white_back.png`](/mascots/sheep_brand_white_back.png) |
| As drawn | [`sheep.png`](/mascots/sheep.png) |
| Red | `#A62219` → `#D03C4A` |

On a dark background the white inside an animal — the wool, the screen, the
keys — stays white: it is part of the drawing, not the surface behind it.

## Colors

**One red, and it is the mark's.** The circle in the wordmark, the red ink of
every mascot above and the accent of this site are one value, `#D03C4A`. The
dark theme lifts the accent to `#F0606D`. `CONVENTION.md` in
abap2UI5/abap2UI5.github.io writes the same accent down for every abap2UI5
site, the [playground](https://abap2ui5.github.io/browser-playground/) and the
[sample catalog](https://abap2ui5.github.io/samples-site/) included.

| | Hex | Where |
| --- | --- | --- |
| <span style="display:inline-block;width:1.15em;height:1.15em;vertical-align:-0.2em;border-radius:3px;background:#D03C4A"></span> Red | `#D03C4A` | the circle in the mark, the red ink of the mascots, and the accent of the site — links, buttons; `#F0606D` in dark |
| <span style="display:inline-block;width:1.15em;height:1.15em;vertical-align:-0.2em;border:1px solid var(--vp-c-divider);border-radius:3px;background:#FFFFFF"></span> White | `#FFFFFF` | the wordmark knocked out of the circle |

The site's tokens are in `docs/.vitepress/theme/style.css`. Take the hex
values from this table, not from a screenshot with a color dropper: a PNG
scaled in a browser hands you an interpolated pixel, a color that appears
nowhere in the brand.

## Using the Mark

abap2UI5 is [MIT licensed](/resources/license), these files included. The rules
below are therefore a request, not a license term; they keep the mark
recognizable:

- **Use it to refer to the project.** A talk, a blog post, a slide about your
  integration, a badge in your readme — no permission needed.
- **Do not redraw or recolor it.** The red is `#D03C4A`, the circle is a
  circle, the wordmark is not retyped in another font. Scale it; that is all.
- **Do not stretch it.** Both files are close to square but not exactly square.
  Set one dimension and let the other follow.
- **Leave it room.** Roughly half the circle's diameter of clear space on every
  side, free of other logos and text.
- **Do not imply endorsement.** The mark next to your product name reads as "the
  project ships this". Say "built with abap2UI5" instead — that is accurate and
  needs no mark at all.
- **The animals are not the mark.** The same rules cover them, with one more:
  a mascot may sit next to the logo, illustrate a slide or head a post, but the
  thing that identifies the project is the red circle.

For anything this page does not answer — a print resolution, a variant that
does not exist here, permission for something the list above rules out — write
to <contact@abap2UI5.org>.
