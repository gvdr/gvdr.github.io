# Repository Guidelines

## Project Overview

`gvdr.github.io` is Giulio Valentino Dalla Riva's GitHub Pages user site.

- **Main site:** https://gvdallariva.net, which lives in a separate repo (`../gvdallariva`).
- **What this repo is for:** sending visitors on to the main site, optionally after a playful splash page.
- **History:** the old Jekyll blog, CV and 2015 talks were removed on purpose. They exist only in git history. Do not restore or republish them.

## Architecture & Data Flow

- **Plain static files:** `.nojekyll` disables Jekyll, so GitHub Pages serves every file exactly as committed from `master`. There is no build, CI or custom domain.
- **Home page:** `/` serves `index.html`, which meta-refreshes to `https://gvdallariva.net/`.
- **Unknown paths:** any other URL (including old links like `/blog/...`, `/about/`, `/cv/`) gets `404.html`, which also redirects to the main site and is `noindex`.
- **Project pages:** URLs such as `https://gvdr.github.io/hyrax-data/` are served from their own repos, not from this one. A project repo without its own `404.html` falls back to this one. [INFERENCE: standard GitHub Pages behaviour.]

## Key Directories

There are none. The repo holds only top-level files: `index.html`, `404.html`, `favicon.ico`, `.nojekyll`.

## Development Commands

```bash
python3 -m http.server -d . 8000   # local preview (any static server works)
git push origin master             # deploys via GitHub Pages
```

## Code Conventions & Common Patterns

- **Splash pages:**
  - Keep them self-contained in `index.html`: inline CSS and JS, no external build, no framework.
  - Assets go next to it at the top level.
  - Each one must end by sending visitors to `https://gvdallariva.net/`, either by a timed `location.replace(...)` or `<meta http-equiv="refresh" content="N; URL=...">`, or by an obvious link.
- **Keep the `rel="me"` links in `index.html`** (GitHub, darescience.net, hachyderm.io). They provide Mastodon profile verification.
- **Mirror the target:** `404.html` stays a plain redirect to the main site. If the target ever changes, update `index.html` and `404.html` together.
- **Keep it shallow:** no content pages, no blog, no CV, no analytics.

## Important Files

- `index.html`: the root redirect, or the splash page plus redirect.
- `404.html`: catch-all redirect for dead legacy URLs.
- `.nojekyll`: must stay. Without it, GitHub Pages runs Jekyll again.

## Runtime/Tooling Preferences

There is no runtime, package manager or toolchain. Do not add one.

## Testing & QA

There are no tests. Check locally with a static server, then after pushing:

```bash
curl -s https://gvdr.github.io/ | grep -i 'gvdallariva.net'      # root redirects
curl -s https://gvdr.github.io/blog/ | grep -i 'gvdallariva.net' # old URLs hit 404.html
curl -sI https://gvdr.github.io/hyrax-data/                      # project pages still 200
```
