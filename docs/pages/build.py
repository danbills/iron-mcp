"""Render checked mdoc output into a portable GitHub Pages directory."""
from html import escape
from pathlib import Path
import re
import shutil
from urllib.parse import urlsplit, urlunsplit

import markdown
from pygments.formatters import HtmlFormatter


ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "docs/out"
OUTPUT = ROOT / "target/gh-pages"
GROUPS = (
    ("Learn", (
        ("index", "Overview"), ("quickstart", "Quickstart"),
        ("schema", "Schema derivation"), ("examples", "NASA & weather"),
    )),
    ("Extend", (
        ("mcp-skills", "Skills"), ("mcp-apps", "Apps"),
        ("tasks-extension", "Tasks"), ("events", "Events"),
        ("server-card", "Server Cards"),
        ("oauth21-and-stepup", "OAuth & step-up"), ("keycloak-realm", "Keycloak"),
    )),
    ("Developer", (("free", "Tool programs with Cats Free"),)),
    ("Project", (("ai-policy", "AI Policy"),)),
)
REPOSITORY = "https://github.com/danbills/iron-mcp"


def page_links(html, slugs):
    def rewrite(match):
        attribute, value = match.groups()
        link = urlsplit(value)
        if link.scheme or link.netloc:
            return match.group()
        path = link.path
        if path.startswith("../images/"):
            path = path.removeprefix("../")
        elif path in {f"{slug}.md" for slug in slugs}:
            path = path.removesuffix(".md") + ".html"
        elif path.startswith("../../"):
            path = f"{REPOSITORY}/blob/main/{path.removeprefix('../../')}"
        return f'{attribute}="{urlunsplit(link._replace(path=path))}"'

    return re.sub(r'\b(href|src)="([^"]*)"', rewrite, html)


def render(slug, labels):
    source = (SOURCE / f"{slug}.md").read_text()
    body = markdown.markdown(source, extensions=[
        "fenced_code", "codehilite", "tables", "toc",
    ], extension_configs={"codehilite": {"guess_lang": False}})
    body = page_links(body, labels)
    nav_groups = []
    for group, pages in GROUPS:
        links = []
        for destination, label in pages:
            current = ' aria-current="page"' if slug == destination else ""
            links.append(f'<li><a href="{destination}.html"{current}>{escape(label)}</a></li>')
        nav_groups.append(f'<h2>{group}</h2><ul>{"".join(links)}</ul>')
    title = escape(source.splitlines()[0].removeprefix("# "))
    return f"""<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>{title} | iron-mcp</title>
  <link rel="stylesheet" href="styles.css">
</head>
<body class="{slug}">
  <a class="skip" href="#main">Skip to content</a>
  <header class="masthead">
    <a class="wordmark" href="index.html">iron<span>-</span>mcp</a>
    <a href="{REPOSITORY}">GitHub</a>
  </header>
  <div class="layout">
    <nav aria-label="Documentation">{"".join(nav_groups)}</nav>
    <main id="main">{body}</main>
  </div>
</body>
</html>
"""


def main():
    labels = {slug: label for _, pages in GROUPS for slug, label in pages}
    OUTPUT.mkdir(parents=True, exist_ok=True)
    for slug in labels:
        (OUTPUT / f"{slug}.html").write_text(render(slug, labels))
    shutil.copytree(ROOT / "docs/images", OUTPUT / "images", dirs_exist_ok=True)
    shutil.copyfile(ROOT / "docs/examples/GreetingServer.scala", OUTPUT / "GreetingServer.scala")
    styles = (Path(__file__).with_name("styles.css")).read_text()
    colors = HtmlFormatter(style="friendly").get_style_defs(".codehilite")
    (OUTPUT / "styles.css").write_text(f"{colors}\n{styles}")
    (OUTPUT / ".nojekyll").touch()
    print(f"Rendered {len(labels)} guides to {OUTPUT}")


if __name__ == "__main__":
    main()
