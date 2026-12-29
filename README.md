My personal digital zettelkasten

## Building This Website Locally

Builds a static site with stacked notes, search, query notes and a graph from org-roam files.

```bash
nix-shell --run "python3 build_site.py"
python3 -m http.server -d docs        # http://localhost:8000
```

- Settings are in `site.toml`: sources (`/**` includes subfolders), blocked tags, sizes, colours.
- Output goes to `docs/`. The build empties `docs/n`, `docs/img` and `docs/assets`.
- Publish with GitHub Pages from the `docs/` folder, using `git add -A docs`.
- Check the published titles for private notes before pushing.
- `.site-cache.json` speeds up rebuilds and can be deleted at any time.
- Images from `attachment:` links are read from `~/resource/notes/org/roam/assets`.
