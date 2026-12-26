"""Show an email with all its pictures: aerc's I key (see users/common/aerc.nix).

Reads a whole message on stdin, downloads the pictures its HTML links to, puts
them inside the HTML, and runs the viewer given as arguments on the result. The
viewer can stay offline. w3m could download them itself, but it waits forever
for servers that ignore anything but a browser, and shows few formats.
"""

import base64
import concurrent.futures
import email
import email.policy
import html
import io
import re
import subprocess
import sys
import time
import urllib.parse
import urllib.request

from PIL import Image

AGENT = (
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 "
    "(KHTML, like Gecko) Version/18.0 Safari/605.1.15"
)
DEADLINE = 6  # seconds for all pictures together
MAX_BYTES = 15_000_000
MAX_WIDTH = 1600

IMG = re.compile(r"<img\b[^>]*>", re.I | re.S)


def attr(tag, name):
    m = re.search(
        r"\s" + name + r"\s*=\s*(?:\"([^\"]*)\"|'([^']*)'|([^\s>]+))", tag, re.I
    )
    return html.unescape(next(g for g in m.groups() if g is not None)) if m else None


def pixels(tag, name):
    """The size a tag asks for, from its attribute or its style, or None."""
    value = attr(tag, name) or ""
    if re.fullmatch(r"\s*\d+\s*(px)?\s*", value):
        return int(re.search(r"\d+", value)[0])
    m = re.search(r"(?:^|[;\s])" + name + r"\s*:\s*(\d+)px", attr(tag, "style") or "")
    return int(m[1]) if m else None


def invisible(tag):
    """Whether a tag asks for a tracking pixel or a spacer."""
    return any((pixels(tag, side) or 9) <= 2 or attr(tag, side) == "0"
               for side in ("width", "height"))


def download(url):
    # Links in mail often have raw spaces or accents, which urllib refuses.
    url = urllib.parse.quote(url, safe="%/:=&?~#+!$,;'@()*[]")
    request = urllib.request.Request(url, headers={"User-Agent": AGENT})
    end = time.monotonic() + DEADLINE
    with urllib.request.urlopen(request, timeout=DEADLINE - 1) as r:
        data = b""
        while chunk := r.read(65536):
            data += chunk
            if len(data) > MAX_BYTES or time.monotonic() > end:
                raise ValueError("too big or too slow")
    return data


def to_png(data):
    """(PNG, width, height), with the size it had before any shrinking."""
    with Image.open(io.BytesIO(data)) as im:
        size = im.size
        im = im.convert("RGBA")
        im.thumbnail((MAX_WIDTH, 8 * MAX_WIDTH))
        page = Image.new("RGBA", im.size, "white")
        page.alpha_composite(im)
        out = io.BytesIO()
        page.convert("RGB").save(out, "PNG")
        return out.getvalue(), *size


def new_tag(tag, picture):
    if invisible(tag):
        return ""
    alt = html.escape((attr(tag, "alt") or "").strip())
    if picture is None:
        return f"[{alt or 'picture not loaded'}]"
    png, w, h = picture
    if w <= 2 or h <= 2:  # tracking pixels and spacers
        return ""
    width, height = pixels(tag, "width"), pixels(tag, "height")
    if width is None and height is None:
        width = min(w, 800)
    width = width or max(1, height * w // h)
    height = height or max(1, width * h // w)
    src = base64.b64encode(png).decode()
    return (
        f'<img src="data:image/png;base64,{src}" alt="{alt or 'picture'}" '
        f'width="{width}" height="{height}">'
    )


def main():
    message = email.message_from_binary_file(sys.stdin.buffer, policy=email.policy.default)
    body = message.get_body(("html", "plain"))
    if body is None:
        sys.exit("This message has no text to show.")
    text = body.get_content()
    if body.get_content_type() == "text/plain":
        text = f"<pre>{html.escape(text)}</pre>"

    inside = {
        p["Content-ID"].strip().strip("<>"): p
        for p in message.walk()
        if p["Content-ID"] and not p.is_multipart()
    }

    def load(url):
        if url.lower().startswith("cid:"):
            data = inside[urllib.parse.unquote(url[4:])].get_payload(decode=True)
        elif url.lower().startswith("data:image/"):
            data = base64.b64decode(url.partition(",")[2])
        elif url.lower().startswith(("http://", "https://")):
            data = download(url)
        else:
            raise ValueError("not a picture link")
        return to_png(data)

    tags = [t for t in IMG.findall(text) if not invisible(t)]
    urls = {(attr(t, "src") or "").strip() for t in tags} - {""}
    if urls:
        with open("/dev/tty", "w") as tty:
            tty.write(f"Loading {len(urls)} pictures...\r\n")
    pool = concurrent.futures.ThreadPoolExecutor(16)
    jobs = {url: pool.submit(load, url) for url in urls}
    concurrent.futures.wait(jobs.values(), timeout=DEADLINE)
    pool.shutdown(wait=False, cancel_futures=True)
    pictures = {
        url: job.result()
        for url, job in jobs.items()
        if job.done() and not job.cancelled() and job.exception() is None
    }

    text = IMG.sub(
        lambda m: new_tag(m[0], pictures.get((attr(m[0], "src") or "").strip())), text
    )
    if missing := len(urls) - len(pictures):
        text += f"<p>[{missing} of {len(urls)} pictures could not be loaded]</p>"
    # latin-1 and friends were decoded above, so any charset in the HTML is stale.
    text = re.sub(r"<meta\b[^>]*charset[^>]*>", "", text, flags=re.I)
    return subprocess.run(sys.argv[1:], input=text.encode("utf-8", "replace")).returncode


if __name__ == "__main__":
    import os

    code = main()
    sys.stdout.flush()
    os._exit(code)  # don't wait for downloads that are still stuck
