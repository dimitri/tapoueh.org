#!/usr/bin/env python3
"""Collect link-preview data for the external links of one or more posts.

Usage: python3 -I tools/linkpreviews.py content/post/.../index.md [...]

Writes data/linkpreviews.json (merged, keyed by URL) and stores preview
images under assets/linkpreviews/. Run it when a post's links change, or
to refresh GitHub states; readers never contact the linked sites.

Sources, first match wins:
  - GitHub pull requests and issues: the GitHub API, through `gh`
  - GitHub repositories (and paths inside them): the GitHub API
  - links to a section (#anchor): that section's heading and first paragraph
  - Open Graph / Twitter card tags, then <title> and meta description
Links to this site's own pages are handled by Hugo, not here.
"""
import datetime
import hashlib
import html
import json
import os
import re
import subprocess
import sys
import urllib.parse
import urllib.request

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DATA = os.path.join(ROOT, "data", "linkpreviews.json")
IMGDIR = os.path.join(ROOT, "assets", "linkpreviews")
UA = "Mozilla/5.0 (compatible; tapoueh.org link previews)"
TODAY = datetime.date.today().isoformat()

LINK = re.compile(r"\]\((https?://[^)\s]+)\)")
GH_ITEM = re.compile(r"^https://github\.com/([^/]+)/([^/]+)/(pull|issues)/(\d+)/?(?:#.*)?$")
GH_REPO = re.compile(r"^https://github\.com/([^/]+)/([^/#?]+)/?(.*)$")


def clip(s, n=280):
    s = re.sub(r"\s+", " ", s or "").strip()
    return s if len(s) <= n else s[: n - 1].rsplit(" ", 1)[0] + "…"


def text_of(fragment):
    return clip(html.unescape(re.sub(r"<[^>]+>", " ", fragment)))


def md_text(body):
    """Plain text of a GitHub markdown body: no headings, links or markup."""
    body = re.sub(r"<!--.*?-->", " ", body or "", flags=re.S)
    keep = [l for l in body.splitlines() if not re.match(r"\s*(#|```|\|)", l)]
    t = " ".join(keep)
    t = re.sub(r"!?\[([^\]]*)\]\([^)]*\)", r"\1", t)
    t = re.sub(r"(\*\*|__|`|^\s*>|\s[-*]\s)", " ", t)
    return t


def gh(path):
    out = subprocess.run(["gh", "api", path], capture_output=True, text=True, check=True)
    return json.loads(out.stdout)


def github_item(owner, repo, kind, num):
    issue = gh(f"repos/{owner}/{repo}/issues/{num}")
    state = issue["state"]
    date = issue["created_at"]
    if issue.get("pull_request"):
        pr = gh(f"repos/{owner}/{repo}/pulls/{num}")
        if pr.get("merged_at"):
            state, date = "merged", pr["merged_at"]
        elif state == "closed":
            date = pr["closed_at"]
    elif state == "closed":
        date = issue["closed_at"]
    what = "Pull request" if issue.get("pull_request") else "Issue"
    return {
        "kind": "github",
        "site": f"{owner}/{repo} #{num}",
        "title": issue["title"],
        "badge": state,
        "desc": clip(md_text(issue.get("body")), 200),
        "meta": f"{what} by {issue['user']['login']}, {state} {date[:10]}",
        "asof": TODAY,
    }


def github_release(owner, repo, tag):
    r = gh(f"repos/{owner}/{repo}/releases/tags/{tag}")
    kind = "pre-release" if r.get("prerelease") else "release"
    return {
        "kind": "github",
        "site": f"{owner}/{repo} · {tag}",
        "title": r.get("name") or tag,
        "badge": kind,
        "desc": clip(md_text(r.get("body")), 200),
        "meta": f"{kind.capitalize()} published {r['published_at'][:10]}",
        "asof": TODAY,
    }


def github_repo(owner, repo, rest):
    m = re.match(r"releases/tag/([^/#?]+)", rest or "")
    if m:
        return github_release(owner, repo, m.group(1))
    r = gh(f"repos/{owner}/{repo}")
    where = ""
    m = re.match(r"(commits|tree|blob)/([^#?]+?)/?$", rest or "")
    if m:
        path = m.group(2) if m.group(1) != "blob" else m.group(2).split("/", 1)[-1]
        where = {"commits": "commits on ", "tree": "branch ", "blob": ""}[m.group(1)] + path
    meta = ", ".join(x for x in [r.get("language") or "", f"{r['stargazers_count']} stars"] if x)
    return {
        "kind": "repo",
        "site": "github.com",
        "title": r["full_name"] + (f" · {where}" if where else ""),
        "desc": clip(r.get("description") or ""),
        "meta": meta,
        "asof": TODAY,
    }


def fetch(url):
    req = urllib.request.Request(url, headers={"User-Agent": UA})
    with urllib.request.urlopen(req, timeout=20) as resp:
        ctype = resp.headers.get("Content-Type", "")
        return resp.read(4 * 1024 * 1024), ctype


def meta(page, *names):
    for name in names:
        for m in re.finditer(r"<meta\s[^>]*>", page, re.I):
            tag = m.group(0)
            if re.search(r'(?:property|name)\s*=\s*["\']%s["\']' % re.escape(name), tag, re.I):
                c = re.search(r'content\s*=\s*"([^"]*)"|content\s*=\s*\'([^\']*)\'', tag, re.I)
                if c:
                    return html.unescape(c.group(1) or c.group(2) or "").strip()
    return ""


BLOCK = re.compile(r"</?(?:p|div|h[1-6]|li|dt|dd|section|br|tr)\b[^>]*>", re.I)


def lines(fragment):
    """Text of an HTML fragment, one entry per block element."""
    out = []
    for chunk in BLOCK.split(fragment):
        t = text_of(chunk)
        if t:
            out.append(t)
    return out


def section(page, anchor):
    """Heading and first paragraph of the element a #fragment points to."""
    pat = r"<(\w+)[^>]*\s(?:id|name)\s*=\s*(?:\"%s\"|'%s'|%s(?=[\s>]))[^>]*>"
    a = re.escape(anchor)
    m = re.search(pat % (a, a, a), page)
    if not m:
        return None
    tag = m.group(1)
    end = page.find(f"</{tag}>", m.end())
    head = text_of(page[m.end(): end]) if 0 < end - m.end() < 600 else ""
    rest = page[(end if head else m.end()):][:6000]
    after = lines(rest)
    if not head and after:
        head, after = after[0], after[1:]
    p = re.search(r"<p[^>]*>(.*?)</p>", rest, re.S | re.I)
    desc = text_of(p.group(1)) if p else " ".join(after)
    return (clip(head, 120), clip(desc, 240)) if head else None


def save_image(url, base):
    try:
        img = urllib.parse.urljoin(base, url)
        data, ctype = fetch(img)
        ext = {"image/png": "png", "image/jpeg": "jpg", "image/webp": "webp"}.get(ctype.split(";")[0].strip())
        if not ext or len(data) > 3 * 1024 * 1024:
            return ""
        name = hashlib.sha1(img.encode()).hexdigest()[:12] + "." + ext
        os.makedirs(IMGDIR, exist_ok=True)
        with open(os.path.join(IMGDIR, name), "wb") as f:
            f.write(data)
        return "linkpreviews/" + name
    except Exception as e:  # an image is optional
        print(f"  image skipped: {e}", file=sys.stderr)
        return ""


def webpage(url):
    data, ctype = fetch(url)
    if "html" not in ctype:
        return None
    page = data.decode("utf-8", "replace")
    host = urllib.parse.urlsplit(url).hostname.removeprefix("www.")
    frag = urllib.parse.urlsplit(url).fragment
    title = meta(page, "og:title", "twitter:title")
    if not title:
        t = re.search(r"<title[^>]*>(.*?)</title>", page, re.S | re.I)
        title = text_of(t.group(1)) if t else ""
    desc = meta(page, "og:description", "twitter:description", "description")
    image = meta(page, "og:image", "twitter:image")
    if frag:
        sec = section(page, frag)
        if sec:
            return {"kind": "section", "site": host, "title": sec[0],
                    "desc": sec[1], "meta": clip(title, 80), "asof": TODAY}
    if not title:
        return None
    entry = {"kind": "page", "site": meta(page, "og:site_name") or host,
             "title": clip(title, 120), "desc": clip(desc), "asof": TODAY}
    if image:
        entry["image"] = save_image(image, url)
    return entry


def preview(url):
    m = GH_ITEM.match(url)
    if m:
        return github_item(*m.groups())
    m = GH_REPO.match(url)
    if m and m.group(1) not in ("orgs", "sponsors"):
        return github_repo(*m.groups())
    return webpage(url)


def main(paths):
    try:
        with open(DATA, encoding="utf-8") as f:
            db = json.load(f)
    except FileNotFoundError:
        db = {}
    urls = []
    for p in paths:
        with open(p, encoding="utf-8") as f:
            for u in LINK.findall(f.read()):
                if u not in urls:
                    urls.append(u)
    for u in urls:
        try:
            entry = preview(u)
        except Exception as e:
            print(f"skip {u}: {e}", file=sys.stderr)
            continue
        if entry:
            db[u] = {k: v for k, v in entry.items() if v}
            print(f"ok   {u}: {entry['title'][:60]}")
        else:
            print(f"none {u}")
    os.makedirs(os.path.dirname(DATA), exist_ok=True)
    with open(DATA, "w", encoding="utf-8") as f:
        json.dump(db, f, ensure_ascii=False, indent=1, sort_keys=True)
        f.write("\n")


if __name__ == "__main__":
    main(sys.argv[1:])
