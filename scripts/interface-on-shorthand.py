#!/usr/bin/env python3
"""Write the declaration and the use of an interface as one statement.

Since Ampersand 6 an interface stands outside every CONTEXT block, and its declaration is separate from its use:

    INTERFACE Plots : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE> [ "plot" : name ]
    INTERFACE Plots ON Garden FOR Volunteer

The use may also carry the declaration, which saves writing the name twice:

    INTERFACE Plots ON Garden FOR Volunteer : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE> [ "plot" : name ]

This script rewrites a script in that way. It joins a declaration and a use only if the file has exactly one
declaration and exactly one use of that name, outside comments, strings and preprocessor regions (--#IF),
and if the use stands on a line of its own, with no comment on it or right above it. Everything else stays as it is,
such as an interface that is used on two contexts, or a use of a declaration in another file.

    scripts/interface-on-shorthand.py file.adl dir ...   rewrite the files in place (a directory: its .adl and .ifc files)
    scripts/interface-on-shorthand.py --check file ...   only report which files would change (exit 1 if any)
"""

import os
import re
import sys


def masked(text):
    """The text with comments and purpose texts blanked out, and the inside of strings replaced by 'x'.
    Every position and every line ending stays where it is, so a match in the masked text is a match in the text."""
    out = list(text)
    i, n = 0, len(text)

    def blank(a, b, keep_quotes=False):
        for j in range(a, b):
            if out[j] not in "\r\n":
                out[j] = "x" if keep_quotes else " "

    while i < n:
        if text.startswith("--", i):
            j = text.find("\n", i)
            j = n if j < 0 else j
            blank(i, j)
            i = j
        elif text.startswith("{+", i):
            j = text.find("+}", i + 2)
            j = n if j < 0 else j + 2
            blank(i, j)
            i = j
        elif text.startswith("{-", i):
            depth, j = 1, i + 2
            while j < n and depth:
                if text.startswith("{-", j):
                    depth, j = depth + 1, j + 2
                elif text.startswith("-}", j):
                    depth, j = depth - 1, j + 2
                else:
                    j += 1
            blank(i, j)
            i = j
        elif text[i] == '"':
            j = i + 1
            while j < n and text[j] != '"':
                j += 2 if text[j] == "\\" else 1
            blank(i + 1, min(j, n), keep_quotes=True)
            i = j + 1
        else:
            i += 1
    return "".join(out)


def preprocessor_regions(text):
    """The spans (start, end) between --#IF and --#ENDIF, which the masked text no longer shows."""
    spans, stack = [], []
    for m in re.finditer(r"^[ \t]*--#(IFNOT|IF|ENDIF)\b[^\n]*", text, re.M):
        if m.group(1) in ("IF", "IFNOT"):
            stack.append(m.start())
        elif stack:
            spans.append((stack.pop(), m.end()))
    return spans


NAME = r'(?:"[^"\n]*"|[A-Za-z_][\w.]*)'
# A declaration: the header up to the colon. The group 'head' ends after the name or the label.
DECL = re.compile(
    r"^(?P<head>(?:TRANSACTIONAL[ \t]+)?(?:INTERFACE|API)[ \t]+(?P<name>" + NAME + r")"
    r"(?:\s+LABEL[ \t]+(?:\"[^\"\n]*\"|[^\s:]+))?)(?P<gap>\s*):",
    re.M,
)
# A use on a line of its own: INTERFACE i ON Ctx [FROM "file"] [FOR roles].
USE = re.compile(
    r"^(?:INTERFACE|API)[ \t]+(?P<name>" + NAME + r")[ \t]+(?P<clause>ON[ \t]+[^\r\n:]*?)[ \t]*(?P<eol>\r?\n|\Z)",
    re.M,
)


def convert(text):
    """Return the converted text, and the number of interfaces joined."""
    m_text = masked(text)
    regions = preprocessor_regions(text)

    def in_region(pos):
        return any(a <= pos < b for a, b in regions)

    decls, uses = {}, {}
    for m in DECL.finditer(m_text):
        decls.setdefault(text[m.start("name"):m.end("name")], []).append(m)
    for m in re.finditer(r"^(?:INTERFACE|API)[ \t]+(" + NAME + r")[ \t]+ON\b", m_text, re.M):
        uses.setdefault(text[m.start(1):m.end(1)], []).append(m.start())
    edits = []  # (start, end, replacement)
    for name, ds in decls.items():
        if len(ds) != 1 or len(uses.get(name, [])) != 1:
            continue
        d = ds[0]
        u = USE.match(m_text, uses[name][0])
        if u is None or "--" in text[u.start():u.end()]:
            continue  # the use goes on after its line, or has a comment: leave it
        above = text[text.rfind("\n", 0, max(u.start() - 1, 0)) + 1:u.start()]
        if above.strip().startswith("--"):
            continue  # a comment right above the use explains the use: leave it
        if in_region(d.start()) or in_region(u.start()):
            continue
        clause = text[u.start("clause"):u.end("clause")]
        edits.append((d.end("head"), d.end("head"), " " + clause))
        edits.append((u.start(), u.end(), ""))
    for start, end, new in sorted(edits, key=lambda e: e[0], reverse=True):
        text = text[:start] + new + text[end:]
    return text, len(edits) // 2


def files(args):
    for a in args:
        if os.path.isdir(a):
            for root, _, names in os.walk(a):
                for nm in sorted(names):
                    if nm.endswith((".adl", ".ifc")):
                        yield os.path.join(root, nm)
        else:
            yield a


def main():
    args = sys.argv[1:]
    check = "--check" in args
    args = [a for a in args if a != "--check"]
    changed, total = 0, 0
    for path in files(args):
        with open(path, encoding="utf-8", newline="") as f:
            text = f.read()
        new, joined = convert(text)
        if joined:
            changed += 1
            total += joined
            print(f"{path}: {joined}")
            if not check:
                with open(path, "w", encoding="utf-8", newline="") as f:
                    f.write(new)
    print(f"{total} interfaces joined in {changed} files")
    sys.exit(1 if check and changed else 0)


if __name__ == "__main__":
    main()
