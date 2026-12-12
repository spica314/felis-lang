# Felis website

A single English page written in independent HTML and CSS. The book and detailed
contracts remain in `docs/`, linked on GitHub (`spica314/felis-lang`, branch
`main`). There is no build step, dependency download, JavaScript, external font,
or origin setting. Editing and delivery require no Node.js or npm.

## Static delivery

From the public checkout root, copy exactly these three files to an empty
publication directory chosen by the hosting workflow:

```sh
mkdir -p /tmp/felis-site-public
cp website/index.html website/style.css website/favicon.svg /tmp/felis-site-public/
```

Serve that directory at the origin root, or copy its contents into a host's
`felis/` directory for `/felis/`. The same bytes work in both locations: CSS and
favicon URLs are relative. Use a trailing slash for directory URLs; the static
host should provide its normal directory redirect. No server-side application
or source transformation is needed. Do not publish this README, tool caches,
or files outside the explicit three-file list.

## Local verification

Open `index.html` directly in a browser for offline viewing. For HTTP checks,
Python's standard-library server is one optional local tool, not a delivery
dependency:

```sh
python3 -m http.server 8000 --bind 127.0.0.1 --directory /tmp/felis-site-public
```

Visit `http://127.0.0.1:8000/`, reload, and check the styles and favicon. To check
a subpath, put the same three files in `/tmp/felis-site-preview/felis/`, serve
`/tmp/felis-site-preview`, and visit and reload `/felis/` and `/felis/index.html`.
Check a narrow viewport, readable wrapping, Tab navigation, visible focus, and
all GitHub links. Links open the existing public Markdown guides; they are not
local routes. Verify that publication contains only the three files above.

## External workflow migration

The external hosting repository owns checkout revision, triggers, credentials,
permissions, artifact upload and delivery. Before switching that workflow, its
maintainer must replace the former Node/npm installation and build stages with
the explicit copy step above, then publish that directory. The former `dist/`
output and origin/base environment inputs no longer exist. Clear old deployed
artifacts so obsolete pages and generated assets do not remain accessible.

The old getting-started and documentation routes have been removed without
redirects; update bookmarks to the GitHub guides linked from the home page.
Local search, sidebar, theme switching and sitemap generation are removed.
This repository does not change or deploy the external workflow; the procedure
here is the migration handoff for its maintainer.

## Source and licensing

The HTML and CSS were written for Felis. The local geometric F favicon is retained
unchanged from the original Felis website, where it was created for this project;
no third-party theme code or assets are retained. These source files follow the
repository's MIT OR Apache-2.0 licensing.
