#!/usr/bin/env python3
"""org-roam -> one static page with stacked notes, search and graph. Usage: python3 build_site.py [ORG_DIR...]"""
import base64, hashlib, html as H, json, os, re, shutil, subprocess, sys, tomllib
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

SOURCES = [
    "~/resource/notes/org/roam/zettels",
    "~/resource/notes/org/roam/biblio/notes",
    "~/resource/notes/org/roam/machine/**",
    "~/resource/notes/org/roam/posts/",
]
OUT, HOME, SITE = Path("docs/index.html"), "Welcome", "Kuzey Koç"
BLOCK_TAGS = set(
    "@cred @journal kartaca genyazilim _jlog _j hopi _job _r _f resource contact location _p _wlog _fleeting _b".split()
)
BLOCK_TITLE = re.compile(
    r"^(\d{4}.\d\d.\d\d([ _/]\d\d:\d\d(:\d\d)?)?([ ,]+\w+day)?|\d\d:\d\d|index|TODO.*|DONE.*)$"
)
LINK = "https://zk.invalid/"
ONLY_LINK = re.compile(r"\[\[id:([^\]]+)\]\[[^\]]*\]\]")
BIB = {}  # cite key -> ID of the note whose ROAM_REFS names it
REDIRECT = {}  # ID of an empty heading that is just a link -> the note it links to


def read_org(path):
    """UTF-8 or UTF-16 text; anything else is skipped and reported, so it never gets published."""
    data = path.read_bytes()
    try:
        return data.decode(
            "utf-16" if data[:2] in (b"\xfe\xff", b"\xff\xfe") else "utf-8-sig"
        )
    except UnicodeDecodeError:
        print(f"warning: skipped, not readable text: {path}", file=sys.stderr)
        return ""


def nodes_of(path):
    """Yields public nodes. A blocked tag hides the heading and everything under it."""
    sections = [[0, "", []]]
    for line in read_org(path).splitlines():
        m = re.match(r"(\*+)\s+(.*)", line)
        if m:
            sections.append([len(m[1]), m[2], []])
        else:
            sections[-1][2].append(line)
    stack, out = [], []
    for level, head, lines in sections:
        text = "\n".join(lines)
        drawer = re.search(
            r"^\s*:PROPERTIES:\s*$(.*?)^\s*:END:\s*$\n?", text, re.M | re.S
        )
        props = (
            dict(re.findall(r"^\s*:(\w+):[ \t]*(.*?)\s*$", drawer[1], re.M))
            if drawer
            else {}
        )
        if drawer:
            text = text.replace(drawer[0], "")
        if level == 0:
            title = (
                re.search(r"^#\+title:\s*(.*)$", text, re.M | re.I) or [0, path.stem]
            )[1]
            ft = re.search(r"^#\+filetags:\s*(.*)$", text, re.M | re.I)
            tags = [t for t in re.split(r"[:\s]+", ft[1]) if t] if ft else []
            text = re.sub(r"^#\+(title|filetags):.*$\n?", "", text, flags=re.M | re.I)
        else:
            m = re.search(r"\s+:([\w@#%:]+):\s*$", head)
            title, tags = (head[: m.start()], m[1].split(":")) if m else (head, [])
        while stack and stack[-1]["level"] >= level:
            stack.pop()
        up = stack[-1] if stack else None
        head_text, title = title, re.sub(
            r"\[\[[^\]]*\]\[([^\]]*)\]\]", r"\1", title
        )  # plain title
        tags = list(dict.fromkeys(tags + (up["tags"] if up else [])))
        hidden = (
            bool(BLOCK_TAGS & set(tags))
            or bool(up and up["hidden"])
            or bool(BLOCK_TITLE.match(title))
        )
        node, above = None, up["nodes"] if up else []
        wrapper = (
            ONLY_LINK.fullmatch(head_text.strip())
            if level and not text.strip()
            else None
        )
        if not hidden and props.get("ID"):
            if wrapper:
                REDIRECT[props["ID"]] = wrapper[1]
            else:
                node = {
                    "own": text,
                    "level": level,
                    "id": props["ID"],
                    "title": title,
                    "tags": tags,
                    "body": text,
                    "dir": path.parent,
                    "file": path.name,
                    "created": props.get("CREATED", ""),
                    "aliases": re.findall(r'"([^"]+)"', props.get("ROAM_ALIASES", "")),
                    "refs": re.findall(r"@([\w:.-]*\w)", props.get("ROAM_REFS", "")),
                }
        if (
            not hidden and level
        ):  # every parent shows its whole visible subtree, as the org file does
            for parent in above:
                parent["body"] += f"\n{'*' * level} {head_text}\n{text}"
        if node:
            out.append(node)
        stack.append(
            {
                "level": level,
                "tags": tags,
                "hidden": hidden,
                "nodes": above + ([node] if node else []),
            }
        )
    return out


ASSETS = Path("~/resource/notes/org/roam/assets").expanduser()
QUERY = re.compile(r"<\$list\s+filter=\"(\[[^\"]*)\".*?</\$list>", re.S)


def query(expr, nodes):
    """Static version of TiddlyWiki [tag[a]tag[b]!tag[c]sort[created]reverse[]] lists."""
    want = re.findall(r"(!?)tag\[([^\]]+)\]", expr)
    found = [
        n
        for n in nodes
        if want and all((t in n["tags"]) != bool(neg) for neg, t in want)
    ]
    found.sort(
        key=lambda n: n["created"] if "sort[created]" in expr else n["title"].lower(),
        reverse="reverse[]" in expr,
    )
    items = "".join(
        f'<li><a href="{LINK}{n["id"]}">{H.escape(n["title"])}</a></li>' for n in found
    )
    return f"\n#+begin_export html\n<ul>{items}</ul>\n#+end_export\n"


def asset(node, target):
    """Copies an image referenced by a public note; returns its URL or None."""
    kind, _, name = target.partition(":")
    if not re.search(r"\.(png|jpe?g|gif|svg|webp)$", name, re.I):
        return None
    src = (
        ASSETS / node["id"][:2] / node["id"][2:] / name
        if kind == "attachment"
        else node["dir"] / Path(name).expanduser()
    )
    if not src.is_file():
        return None
    out = hashlib.sha1(str(src).encode()).hexdigest()[:10] + src.suffix
    (OUT.parent / "assets").mkdir(parents=True, exist_ok=True)
    shutil.copy(src, OUT.parent / "assets" / out)
    return "file:assets/" + out


def cites(m):
    refs = [
        r.strip().lstrip("@")
        for c in re.findall(r"\[cite[^:\]]*:([^\]]+)\]", m[0])
        for r in c.split(";")
        if "@" in c
    ]
    sources = {}
    for ref in refs:
        key, _, where = ref.partition(" ")
        page = re.fullmatch(r"pp?\.\s*(.+)", where.strip())
        pages, other = sources.setdefault(key, ([], []))
        (pages if page else other).append(page[1] if page else where.strip())
    rows = ""
    for key, (pages, other) in sources.items():
        pages = sorted(
            set(pages), key=lambda p: [int(x) for x in re.findall(r"\d+", p)]
        )
        parts = (
            [f"p. {pages[0]}" if len(pages) == 1 else f"p. [{', '.join(pages)}]"]
            if pages
            else []
        )
        name = (
            f'<a href="{LINK}{BIB[key]}">{H.escape(key)}</a>'
            if key in BIB
            else H.escape(key)
        )
        rows += (
            f"<li>{name} {H.escape('; '.join(parts + [o for o in other if o]))}</li>"
        )
    return f'\n#+begin_export html\n<ul class="cites">{rows}</ul>\n#+end_export\n'


DIAGRAM = re.compile(
    r"^[ \t]*#\+begin_src[ \t]+(plantuml|d2)\b[^\n]*\n(.*?)^[ \t]*#\+end_src[ \t]*$",
    re.M | re.S | re.I,
)
RENDER = {
    "plantuml": ["plantuml", "-tsvg", "-pipe", "-darkmode"],
    "d2": ["d2", "--theme=200", "-", "-"],
}


def diagram(m, title, cache):
    """Renders a diagram block to an embedded SVG image. On failure the source stays visible."""
    lang, code = m[1].lower(), m[2]
    if lang == "plantuml" and "@start" not in code:
        code = f"@startuml\n{code}@enduml\n"
    key = "diagram:" + hashlib.sha1((lang + code).encode()).hexdigest()
    if key not in cache:
        try:
            env = {
                **os.environ,
                "PLANTUML_SECURITY_PROFILE": "SANDBOX",
            }  # no file or network includes
            svg = subprocess.run(
                RENDER[lang],
                input=code.encode(),
                capture_output=True,
                check=True,
                timeout=90,
                env=env,
            ).stdout
            cache[key] = base64.b64encode(svg).decode()
        except (OSError, subprocess.SubprocessError) as e:
            detail = (
                (getattr(e, "stderr", None) or b"")
                .decode(errors="replace")
                .strip()[:200]
            )
            log(f"warning: {lang} diagram not rendered in '{title}': {detail or e}")
            return m[0]
    return f'#+begin_export html\n<img class="diagram" alt="{lang} diagram" src="data:image/svg+xml;base64,{cache[key]}">\n#+end_export'


def to_html(node, public, names, nodes, cache):
    body = QUERY.sub(lambda m: query(m[1], nodes), node["body"])
    body = DIAGRAM.sub(lambda m: diagram(m, node["title"], cache), body)
    body = re.sub(
        r"(?:^[ \t]*\[cite[^:\]]*:@[^\]]+\].*(?:\n|$))+", cites, body, flags=re.M
    )
    body = re.sub(r"\s*\(\[\[pdfpage:[^\]]*\]\[[^\]]*\]\]\)", "", body)
    body = re.sub(r"\[cite:@([^\]]+)\]", r"\1", body)

    def link(m):
        target, label = m[1], m[2] or m[1]
        if target.startswith("id:"):
            found = REDIRECT.get(target[3:], target[3:])
            return f"[[{LINK}{found}][{label}]]" if found in public else label
        if target.startswith(("http:", "https:")):
            return m[0]
        if target.startswith(("file:", "attachment:")):
            url = asset(node, target)
            return f"[[{url}]]" if url else label  # never publish local paths
        found = names.get(target.lower())  # [[Title]] wikilinks
        return f"[[{LINK}{found}][{label}]]" if found else label

    body = re.sub(r"\[\[([^\]]+)\](?:\[([^\]]*)\])?\]", link, body)
    body = "#+OPTIONS: H:9\n" + body
    key = hashlib.sha1(body.encode()).hexdigest()
    if key not in cache:
        cache[key] = subprocess.run(
            ["pandoc", "-f", "org", "-t", "html5"],
            input=body,
            text=True,
            capture_output=True,
            check=True,
            timeout=60,
        ).stdout
    return cache[key]


def date_of(n):
    """YYYY-MM-DD HH:MM from :CREATED:, else from a timestamped file name."""
    m = re.search(r"(\d{4}-\d\d-\d\d)(?:\D+?(\d\d:\d\d))?", n["created"])
    if m:
        return f"{m[1]} {m[2] or ''}".strip()
    m = re.match(r"(\d{4})(\d\d)(\d\d)(\d\d)(\d\d)", n["file"])
    return f"{m[1]}-{m[2]}-{m[3]} {m[4]}:{m[5]}" if m and not n["level"] else ""


def plain(org):
    """Org source to searchable text."""
    org = re.sub(r"^[ \t]*(:\w+:.*|#\+.*|\[cite.*)$|<[$/][^>]*>", "", org, flags=re.M)
    org = re.sub(
        r"\[\[[^\]]*\](?:\[([^\]]*)\])?\]", lambda m: m[1] or m[0].strip("[]"), org
    )
    return " ".join(re.sub(r"^\*+ |[~=]", " ", org, flags=re.M).split())


def extract_images(html):
    """Embedded diagrams become files, so a note stays small."""

    def save(m):
        data = base64.b64decode(m[1])
        name = hashlib.sha1(data).hexdigest()[:16] + ".svg"
        (OUT.parent / "img").mkdir(exist_ok=True)
        (OUT.parent / "img" / name).write_bytes(data)
        return f'src="img/{name}"'

    return re.sub(r'src="data:image/svg\+xml;base64,([^"]*)"', save, html)


def log(message):
    print(message, flush=True)


def main():
    global OUT, BLOCK_TAGS
    conf = Path(__file__).with_name("site.toml")
    cfg = tomllib.loads(conf.read_text(encoding="utf-8")) if conf.exists() else {}
    OUT = Path(cfg.get("output", OUT))
    BLOCK_TAGS = set(cfg.get("blocked_tags", BLOCK_TAGS))
    files = {}
    for d in sys.argv[1:] or cfg.get("sources", SOURCES):
        deep = d.rstrip("/").endswith("/**")  # opt in to subfolders
        root = Path(d.rstrip("/").removesuffix("/**")).expanduser()
        if not root.is_dir():
            log(f"warning: source folder not found: {root}")
        for f in sorted(root.glob("**/*.org" if deep else "*.org")):
            if not any(p.startswith(".") for p in f.relative_to(root).parts):
                files[f.resolve()] = f  # a folder listed twice is read once
    files = list(files.values())
    log(f"reading {len(files)} org files")
    nodes = []
    for i, f in enumerate(files, 1):
        nodes += nodes_of(f)
        if i % 200 == 0:
            log(f"  read {i}/{len(files)}")
    log(f"{len(nodes)} public notes, converting (the first run is the slowest)")
    if not nodes:
        sys.exit("no public notes found")
    unique = {}
    for n in nodes:
        if n["id"] in unique:
            log(
                f"warning: duplicate ID, keeping '{unique[n['id']]['title']}' and dropping '{n['title']}' in {n['dir']}"
            )
        else:
            unique[n["id"]] = n
    nodes = list(unique.values())
    public = set(unique)
    BIB.update({key: n["id"] for n in nodes for key in n["refs"]})
    for sub in ("n", "img", "assets"):
        shutil.rmtree(OUT.parent / sub, ignore_errors=True)
    (OUT.parent / "n").mkdir(parents=True, exist_ok=True)
    cache_file = Path(".site-cache.json")
    cache = json.loads(cache_file.read_text()) if cache_file.exists() else {}
    names = {s.lower(): n["id"] for n in nodes for s in [*n["aliases"], n["title"]]}

    def convert(n):
        try:
            return to_html(n, public, names, nodes, cache)
        except subprocess.TimeoutExpired:
            log(f"warning: pandoc timed out, note left empty: {n['title']}")
        except subprocess.CalledProcessError as e:
            log(
                f"warning: pandoc failed, note left empty: {n['title']}: {e.stderr.strip()[:200]}"
            )
        return ""

    data, texts = [], {}
    pool = ThreadPoolExecutor(os.cpu_count())  # pandoc runs on every core
    for i, (n, html) in enumerate(zip(nodes, pool.map(convert, nodes)), 1):
        if i % 50 == 0 or i == len(nodes):
            log(f"  converted {i}/{len(nodes)}")
            cache_file.write_text(
                json.dumps(dict(cache))
            )  # an interrupted run resumes from here
        links = sorted(set(re.findall(re.escape(LINK) + r'([^"]+)', html)) - {n["id"]})
        file = f"n/{hashlib.sha1(n['id'].encode()).hexdigest()[:16]}.html"
        html = extract_images(html)
        (OUT.parent / file).write_text(html, encoding="utf-8")
        texts[n["id"]] = plain(n["own"])
        version = hashlib.sha1(html.encode()).hexdigest()[
            :8
        ]  # changed notes bypass the browser cache
        data.append(
            {
                "id": n["id"],
                "title": n["title"],
                "tags": n["tags"],
                "aliases": n["aliases"],
                "date": date_of(n),
                "links": links,
                "snip": texts[n["id"]][:140],
                "f": f"{file}?v={version}",
            }
        )
    fonts = Path(__file__).with_name("fonts")
    if fonts.is_dir():
        shutil.copytree(fonts, OUT.parent / "fonts", dirs_exist_ok=True)
    index = {d["id"]: i for i, d in enumerate(data)}
    edges = [(index[d["id"]], index[l]) for d in data for l in d["links"] if l in index]
    key = (
        "layout:" + hashlib.sha1(json.dumps([list(index), edges]).encode()).hexdigest()
    )
    if key not in cache:
        from layout import layout

        log("computing the graph layout (only when links change)")
        for old in [k for k in cache if k.startswith("layout:")]:
            del cache[old]
        cache[key] = [layout(len(data), edges, 2), layout(len(data), edges, 3)]
    for d, flat, deep in zip(data, *cache[key]):
        d["p"], d["q"] = flat, deep
    search = json.dumps(texts, ensure_ascii=False)
    (OUT.parent / "search.json").write_text(search, encoding="utf-8")
    search_v = hashlib.sha1(search.encode()).hexdigest()[:8]
    cache_file.write_text(json.dumps(cache))
    log("writing the page")
    OUT.parent.mkdir(parents=True, exist_ok=True)
    icon, fav = "", Path(cfg.get("favicon", ""))
    if fav.is_file():
        icon = "favicon" + fav.suffix
        shutil.copy(fav, OUT.parent / icon)
    else:
        log(f"warning: favicon not found: {fav}")
    blob = json.dumps(
        {
            "home": cfg.get("home", HOME),
            "site": cfg.get("title", SITE),
            "icon": icon,
            "ui": cfg.get("ui", {}),
            "graph": cfg.get("graph", {}),
            "colors": cfg.get("tag_colors", {}),
            "searchV": search_v,
            "notes": data,
        },
        ensure_ascii=False,
    ).replace("<", "\\u003c")
    OUT.parent.mkdir(exist_ok=True)
    OUT.write_text(
        Path(__file__).with_name("template.html").read_text().replace("__DATA__", blob),
        encoding="utf-8",
    )
    print(f"{len(data)} notes -> {OUT}")


if __name__ == "__main__":
    main()
