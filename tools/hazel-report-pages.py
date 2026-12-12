#!/usr/bin/env python3
"""The Hazel reports that discuss Fumola: a page each under pages/hazel-reports/NNN/,
and their list on the homepage between the publications and the Hazel papers
(#hazel-reports, before #hazel-papers).

The data is pages/hazel-reports/reports.json, one entry a report:
  {"n": "085", "title": ..., "date": ..., "lede": one sentence for the homepage,
   "found": [paragraphs, HTML allowed], "sections": [[anchor, label], ...]}

Each page is the press page's shell (its styles, outline and script, so every
page on the host carries its own and nothing is fetched) with its own <main>.
Run it after editing reports.json; it rewrites the pages and the homepage's
list between its two markers, and nothing else.

  python3 tools/hazel-report-pages.py
"""
import html
import json
import os
import re

ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "pages")
SERIES = "https://matthewhammer.org/hazel/reports/"
BEGIN = "<!-- hazel-reports: begin (tools/hazel-report-pages.py writes this list) -->"
END = "<!-- hazel-reports: end -->"


def read(p):
    with open(os.path.join(ROOT, p)) as f:
        return f.read()


def write(p, s):
    path = os.path.join(ROOT, p)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(s)


def esc(s):
    return html.escape(s, quote=True)


def shell(title, description):
    """The press page with its <main> taken out: (before, after)"""
    press = read("press/index.html")
    head, rest = press.split("<main>", 1)
    _, tail = rest.split("</main>", 1)
    head = re.sub(r"<title>.*?</title>", "<title>" + esc(title) + "</title>", head, count=1)
    head = re.sub(r'<meta name="description" content="[^"]*">',
                  '<meta name="description" content="' + esc(description) + '">', head, count=1)
    head = head.replace('<li><span class="here">Press</span></li>', '<li><a href="/press/">Press</a></li>')
    # report pages are under the homepage's list, so the outline names that list as where you are
    if "/#hazel-reports" not in head:
        head = head.replace('<li><a href="/">Home</a></li>',
                            '<li><a href="/">Home</a></li>\n        <li><a href="/#hazel-reports">Hazel reports</a></li>', 1)
    return head + "<main>", "</main>" + tail


def page(r):
    n = r["n"]
    url = SERIES + n + "/"
    title = "Fumola — Hazel report " + str(int(n)) + ": " + r["title"]
    before, after = shell(title, r["lede"])
    found = "\n".join("        <p>" + p + "</p>" for p in r["found"])
    secs = ""
    if r.get("sections"):
        secs = ("\n        <p>Where it says so:</p>\n        <ul>\n"
                + "\n".join('          <li><a href="' + url + "#" + esc(a) + '">' + esc(l) + "</a></li>"
                            for a, l in r["sections"])
                + "\n        </ul>")
    body = f"""
      <p class="back"><a href="/">fumola</a> / <a href="/#hazel-reports">Hazel reports</a> / {esc(n)}</p>
      <header>
        <h1>{esc(r["title"])}</h1>
        <p class="tagline">
          Report {int(n)} in Matthew Hammer's <a href="{SERIES}">series on Hazel</a>,
          {esc(r["date"])}: <a href="{url}">read the report</a>.
          This page says what it found about Fumola.
        </p>
      </header>

      <section id="found">
        <h2>What it found about Fumola<a class="anchor" href="#found" aria-label="Copy link to this heading">#</a></h2>
{found}{secs}
      </section>
    """
    write("hazel-reports/" + n + "/index.html", before + body + after)


def homepage(reports):
    rows = []
    for r in reports:
        rows.append(f"""          <li>
            <span class="pub-title"><a href="/hazel-reports/{r["n"]}/">{esc(r["title"])}</a></span>
            <span class="pub-venue">Report {int(r["n"])} &middot; {esc(r["date"])} &middot; <a href="{SERIES}{r["n"]}/">the report</a></span>
            <span class="pub-why">{r["lede"]}</span>
          </li>""")
    block = f"""{BEGIN}
        <h3 id="hazel-reports">Reports in the Hazel series<a class="anchor" href="#hazel-reports" aria-label="Copy link to this heading">#</a></h3>
        <p>
          Matthew Hammer's <a href="{SERIES}">reports on Hazel</a>, the ones
          where Fumola is a subject: as a prototype for Hazel's own semantics,
          as the other side of a comparison, or as the source of a data
          structure. Each has a page here saying what it found about Fumola.
        </p>

        <ul class="pubs">
{chr(10).join(rows)}
        </ul>
        {END}"""
    idx = read("index.html")
    if BEGIN in idx:
        idx = re.sub(re.escape(BEGIN) + ".*?" + re.escape(END), lambda _: block, idx, count=1, flags=re.S)
    else:
        anchor = '        <h3 id="hazel-papers">'
        assert idx.count(anchor) == 1
        idx = idx.replace(anchor, "        " + block + "\n\n" + anchor, 1)
    write("index.html", idx)


def main():
    with open(os.path.join(ROOT, "hazel-reports", "reports.json")) as f:
        reports = json.load(f)
    reports.sort(key=lambda r: r["n"], reverse=True)
    for r in reports:
        page(r)
    homepage(reports)
    print(len(reports), "report pages; the homepage's list rewritten")


if __name__ == "__main__":
    main()
