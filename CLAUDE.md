# restateinsight

Quarto-based personal blog deployed to Netlify at restateinsight.com.
Focus: economics, urban analytics, and data visualization (primarily Brazil).

- **Never run a bare `quarto render` to "sync", "rebuild", or "regenerate" `_site/`.**
  It re-renders all ~165 documents (slow) and can leave stray intermediate
  `.html` / `index_files/` next to the source `.qmd` files. `freeze: true` only
  caches R *compute*, not HTML rendering — it does **not** make a full render
  cheap. CI renders the whole site on every push; `_site/` is local and ignored
  by git.

## Commands

```bash
quarto preview                 # local dev server on port 4200
quarto render <path/to/file>   # render ONE page only (see warning below)
```

Pushing to `main` deploys the site: GitHub Actions renders it and publishes to
Netlify. Pull requests get a preview link.

> **Never run a bare `quarto render`.** It rebuilds all ~165 documents from
> scratch (minutes long). Always scope renders to the file(s) you changed:
> `quarto render posts/<cat>/<slug>/index.qmd`. The one exception is a fresh
> clone, which has no `_site/` yet. See the Gotchas section.

## Architecture

```
posts/<category>/<slug>/                  # blog posts as index.qmd + assets
  brazil-in-charts/                       # Brazil-focused analysis
  general-posts/                          # general topics
  shiny-apps/                             # interactive app posts
  tutorial-ggplot2/
  tutorial-tidyverse/
static/images/posts/<post-slug>/          # charts highlighted from a blog post
static/images/standalone/                 # charts without a blog post
static/images/chart-challenge/<year>/     # 30DayChartChallenge images
static/gallery/gallery.json               # gallery metadata registry
_freeze/                                  # cached computation results
```

- **`static/data/README.md`** — dataset → producing-script → source manifest,
  the gitignore/whitelist policy, and the raw-input path coupling. Read it
  before touching anything under `static/data/`.
- **`static/images/README.md`** — image-directory taxonomy and the two distinct
  "thumbnail" systems (auto-generated gallery `thumbs/` vs hand-made post-card
  `thumbnails/`). Read it before reorganizing images.
- **Data-extraction scripts are canonical at `static/data-raw/R/`** (git-tracked).
  There is no second copy — the old untracked `static/data/raw/R/` was removed.

## Gallery Workflow

When adding new charts to the gallery:

1. Drop image into the matching folder:
   - `static/images/posts/<post-slug>/` — charts from a blog post (1–2 highlights per post; `<post-slug>` must match the post's folder name under `posts/<category>/<slug>/`)
   - `static/images/standalone/` — charts without an associated post
   - `static/images/chart-challenge/<year>/` — 30DayChartChallenge submissions
2. `Rscript R/build_thumbs.R` — generates WebP thumbnails (1200px, 85% quality)
3. `Rscript R/build_gallery.R` — prints JSON template entries for unregistered images (auto-fills `post` URL when the slug matches an existing post)
4. Paste template into `static/gallery/gallery.json`, fill in all `TODO` fields
5. `quarto preview` (or `quarto render gallery.qmd`) to rebuild — never a bare `quarto render`

Interactive pages (D3/JS from the ekio-viz repo) live in
`static/interactive/<slug>/`, synced with `Rscript R/sync_interactive.R`,
and are embedded in a wrapper post through an iframe. See "Adding an
interactive page" in `GALLERY.md`.

Thumbnails live at `<image-dir>/thumbs/<stem>.webp`. Requires ImageMagick (`brew install imagemagick`).

Gallery images must be PNG, not SVG — choropleth/map SVGs run 2–30 MB and
are served full-size on card click. Convert any SVG to a 2400px-wide PNG
before registering it.

### Sourcing gallery images

- **Old posts** (figures cached as unnamed chunks under `_freeze/`):
  `Rscript R/import_freeze.R <post-slug>` — opens a contact sheet of that
  post's rendered figures, prompts for picks, and copies them with a
  descriptive kebab-case name into `static/images/posts/<slug>/`. Never
  re-render old posts just to export figures.
- **New posts**: export the 1–2 highlight figures explicitly with
  `save_highlight()` from `R/save_highlight.R` (ragg PNG, 300 dpi, white
  background) in a chunk with `output: false`. Slug is auto-detected from
  the post directory.

## New Blog Posts

Create `posts/<category>/<YYYY-MM-slug>/index.qmd`. The `_metadata.yml` in `posts/` sets shared defaults.

Every post needs a `description:`, and a cover in `image:` must be a PNG or JPG:
social media show no SVG previews. `R/check_site.R` fails the deploy otherwise.
Site pages outside `posts/` use `description-meta:`, which search engines read
but the page does not show.

Keep pages and the git history light after rendering a new or re-executed post,
before committing it:

1. `Rscript R/optimize_figures.R --apply` — minifies heavy SVGs, turns the
   largest frozen maps into WebP, trims Leaflet coordinates, and compresses the
   PNGs not yet committed, without loss. Requires
   `brew install svgo librsvg webp oxipng`.
2. `quarto render blog.qmd`, then `Rscript R/listing_thumbs.R --build` — makes
   the 800px card thumbnail of the post cover. Commit `static/images/listing/`.

Two steps need no action: `R/lazy-images.lua` defers the images of each post,
and CI compresses PNGs before deploying the live site. Pull request previews
skip that compression, so they are heavier than the live site.

## Draft Posts

A post with `draft: true` renders to a 90-byte empty page. That is Quarto's
default `draft-mode: gone`, not a bug — it keeps draft content off
restateinsight.com.

To read a draft, use the `draft` profile, which sets `draft-mode: visible` and
redirects output to the untracked `_site-draft/`.

```bash
R/preview-draft.sh posts/<category>/<slug>/index.qmd            # serves on port 4201
R/preview-draft.sh posts/<category>/<slug>/index.qmd --reseed   # after _site/ moved on
```

The script copies `_site/` into `_site-draft/` on first run, preserving mtimes.
That seeding is what keeps the preview server from rebuilding all ~165
documents into an empty output dir. Pass `--reseed` when the rest of the site
has changed enough that the copy feels stale.

- **Never render a draft into `_site/`.** A plain `quarto render <draft>`
  overwrites its page with the empty stub, and a plain `quarto preview` then
  serves that stub — preview only re-renders inputs newer than their output, so
  the draft looks permanently blank until the `.qmd` is saved again. This is the
  usual cause of "the draft preview is empty".
- `blog.qmd` carries `exclude: draft: true` in its listing, so drafts stay out
  of the blog grid even under the draft profile. Open the post by its direct URL.
- Rendering a changed draft updates its `_freeze/` entry, same as any post.
- Quarto reports "Terminating existing preview server" on launch, so the draft
  preview and a normal `quarto preview` do not run side by side.

## Gotchas

- **Never run a bare `quarto render` to "sync", "rebuild", or "regenerate" `_site/`.**
  It re-renders all ~165 documents (slow) and can leave stray intermediate
  `.html` / `index_files/` next to the source `.qmd` files. `freeze: true` only
  caches R *compute*, not HTML rendering — it does **not** make a full render
  cheap. CI renders the whole site on every push; `_site/` is local and ignored
  by git.
  - To rebuild specific pages: `quarto render posts/<cat>/<slug>/index.qmd` (one
    or more explicit paths), or use `quarto preview` for iterating.
  - **Deploys come from GitHub Actions only** (`.github/workflows/netlify.yml`).
    It renders the site from the sources and `_freeze/`, so a post reaches
    production only when its `_freeze/` entry is committed. `netlify.toml`
    turns off Netlify's own builds.
  - If a full render was started by mistake: kill it, then `git clean -fd`
    (excluding any pre-existing untracked dirs) to delete the stray root-level
    `.html` and `index_files/` intermediates.
- **`_quarto.yml` controls the entire website.** Edit with extreme care — a bad change here can break every page. Test with `quarto preview` before committing.
- **`freeze: true`** is set in `posts/_metadata.yml`, so post compute outputs are cached under `_freeze/`. Don't delete `_freeze/` casually — re-running every post's code is slow.
  - A project render replays the frozen markdown and never executes, but it also **ignores source edits**: the freeze stores its own copy of the front matter and body.
  - `quarto render <file>` always executes, freeze or not. `quarto render <file> --use-freezer` replays the freeze without executing.
  - After a presentation-only front matter edit or a URL/path replacement against a current freeze, run `Rscript R/bless_freeze.R` (dry run, `--apply` to write). Other edits require a fresh render.
  - `R/check_site.R` fails the deploy when the prose of a published post differs
    from its `_freeze/` entry, which means the edit is not on the site. Edits to
    code chunks and front matter are not compared, nor is text deleted from a
    post with an `asis` chunk.
  - `Rscript R/prune_build_cache.R` removes orphaned `_freeze/` entries and stale `.quarto/` session temp dirs. Figures that no page shows (left behind when a chunk gets a label) double as visual references: move them with `--archive-to <folder>`, never delete them.
  - Migration status and open work: `_notes/migration-plan.md`.

## Code Style

Use RStudio-style section headers: `# Section ----`, `## Subsection ----`. Never box-style `====` headers.
