#!/usr/bin/env python3
"""Move the interfaces of an Ampersand script out of its CONTEXT blocks (Ampersand 6).

Since Ampersand 6 an interface stands outside every CONTEXT block, and its declaration is separate from its use:

    INTERFACE Plots : "_SESSION";V[SESSION*Plot] cRud BOX<TABLE> [ "plot" : name ]
    INTERFACE Plots ON Garden FOR Volunteer

This script rewrites a script in that way. Every interface inside a block `CONTEXT X ... ENDCONTEXT`
moves to just after `ENDCONTEXT`: its declaration without `FOR`, followed by its use `INTERFACE i ON X`
with the roles that followed `FOR`. Comments and layout inside an interface stay as they are.
A file without interfaces inside a block is left alone.

    scripts/interfaces-outside-contexts.py file.adl dir ... rewrite the files in place (a directory: its .adl and .ifc files)
    scripts/interfaces-outside-contexts.py --check file ...  only report which files would change (exit 1 if any)
"""

import re
import sys

# The keywords with which an element of a context starts. An interface ends where one of them starts,
# outside brackets, strings and comments.
ELEMENT_KEYWORDS = {
    "ENDCONTEXT", "PATTERN", "ENDPATTERN", "PROCESS", "ENDPROCESS", "RELATION", "RULE", "CONCEPT",
    "INTERFACE", "API", "TRANSACTIONAL", "VIEW", "IDENT", "PURPOSE", "POPULATION", "ROLE", "ENFORCE",
    "CLASSIFY", "REPRESENT", "META", "INCLUDE", "SERVICE", "PRAGMA", "CONTEXT",
}


def tokens(text):
    """Yield (kind, start, end, value) for the tokens that matter: words, brackets, and the rest is skipped.
    Strings, comments and purpose texts ({+ ... +}) are skipped as a whole."""
    i, n = 0, len(text)
    while i < n:
        c = text[i]
        if text.startswith("--", i):
            j = text.find("\n", i)
            i = n if j < 0 else j
        elif text.startswith("{+", i):
            j = text.find("+}", i + 2)
            i = n if j < 0 else j + 2
        elif text.startswith("{-", i):
            depth, j = 1, i + 2
            while j < n and depth:
                if text.startswith("{-", j):
                    depth, j = depth + 1, j + 2
                elif text.startswith("-}", j):
                    depth, j = depth - 1, j + 2
                else:
                    j += 1
            i = j
        elif c == '"':
            j = i + 1
            while j < n and text[j] != '"':
                j += 2 if text[j] == "\\" else 1
            yield ("string", i, j + 1, text[i + 1 : j])
            i = j + 1
        elif c in "[]()":
            yield ("bracket", i, i + 1, c)
            i += 1
        elif c.isalpha() or c == "_":
            j = i
            while j < n and (text[j].isalnum() or text[j] in "_."):
                j += 1
            yield ("word", i, j, text[i:j])
            i = j
        else:
            i += 1


def line_start(text, i):
    return text.rfind("\n", 0, i) + 1


def convert(text):
    """Return the converted text, and the number of interfaces moved."""
    toks = list(tokens(text))
    out, moved, pos = [], 0, 0
    k = 0
    while k < len(toks):
        kind, s, e, v = toks[k]
        # A block starts with CONTEXT Name, and not with the inclusion statement CONTEXT A INCLUDES B.
        if kind == "word" and v == "CONTEXT" and line_start(text, s) == s - len(text[line_start(text, s):s]):
            name_tok = toks[k + 1] if k + 1 < len(toks) else None
            after = toks[k + 2] if k + 2 < len(toks) else None
            if name_tok is None or name_tok[0] not in ("word", "string"):
                k += 1
                continue
            # Skip an inclusion statement: CONTEXT A [NAMED x] (, B)* INCLUDES ...
            m = k + 1
            is_inclusion = False
            while m < len(toks) and toks[m][0] in ("word", "string") and toks[m][3] not in ELEMENT_KEYWORDS:
                if toks[m][3] == "INCLUDES":
                    is_inclusion = True
                    break
                m += 1
            if is_inclusion:
                k = m + 1
                continue
            # A name in double quotes is the deprecated form; the name of the context is the identifier the compiler makes of it.
            ctx_name = context_identifier(name_tok[3]) if name_tok[0] == "string" else name_tok[3]
            # Find the ENDCONTEXT of this block, and the interfaces inside it.
            m = k + 2
            interfaces = []
            end_index = None
            block_depth = 0
            while m < len(toks):
                kind2, s2, e2, v2 = toks[m]
                if kind2 == "bracket":
                    block_depth += 1 if v2 in "[(" else -1
                    m += 1
                    continue
                if kind2 == "word" and v2 == "ENDCONTEXT":
                    end_index = m
                    break
                previous = toks[m - 1][3] if m > 0 and toks[m - 1][0] == "word" else ""
                if (
                    kind2 == "word"
                    and v2 in ("INTERFACE", "API", "TRANSACTIONAL")
                    and block_depth == 0
                    and previous != "PURPOSE"
                    and text[line_start(text, s2):s2].strip() == ""
                ):
                    start = m
                    if v2 == "TRANSACTIONAL":
                        m += 1
                    # the header: name (possibly quoted), optional LABEL, optional FOR roles, then ':'
                    ifc = {"start": toks[start][1]}
                    # find the end of the interface: the first element keyword at bracket depth 0 that starts a line
                    # and is indented no deeper than the header (a deeper INTERFACE is a reference inside it)
                    header_indent = s2 - line_start(text, s2)
                    depth, q = 0, m + 1
                    while q < len(toks):
                        kq, sq, eq, vq = toks[q]
                        before = text[line_start(text, sq):sq]
                        if kq == "bracket":
                            depth += 1 if vq in "[(" else -1
                        elif kq == "word" and depth == 0 and vq in ELEMENT_KEYWORDS and before.strip() == "" and len(before) <= header_indent:
                            break
                        q += 1
                    ifc["end"] = toks[q][1] if q < len(toks) else len(text)
                    interfaces.append(ifc)
                    m = q
                    continue
                m += 1
            if end_index is None or not interfaces:
                k = (end_index or k) + 1
                continue
            end_tok = toks[end_index]
            # The use after ON names the context by its identifier, so the header gets that identifier too,
            # with the quoted text as its label when the two differ.
            if name_tok[0] == "string":
                out.append(text[pos : name_tok[1]])
                out.append(ctx_name if ctx_name == name_tok[3] else ctx_name + ' LABEL "' + name_tok[3] + '"')
                pos = name_tok[2]
            # Cut the interfaces out of the block and put them after ENDCONTEXT.
            for ifc in interfaces:
                begin = line_start(text, ifc["start"])
                # Comment lines right above the interface describe it, so they move along.
                while begin > pos:
                    prev = line_start(text, begin - 1)
                    if text[prev:begin].strip().startswith("--"):
                        begin = prev
                    else:
                        break
                # Comment and blank lines at the end belong to what follows the interface.
                end = ifc["end"]
                while end > begin:
                    prev = line_start(text, end - 1)
                    if prev < end and (text[prev:end].strip() == "" or text[prev:end].strip().startswith("--")) and prev > line_start(text, ifc["start"]):
                        end = prev
                    else:
                        break
                out.append(text[pos:begin])
                pos = end
                ifc["text"] = text[begin:end].rstrip() + "\n"
            out.append(text[pos:end_tok[2]])
            pos = end_tok[2]
            out.append("\n")
            for ifc in interfaces:
                out.append("\n" + split_interface(ifc["text"], ctx_name))
            moved += len(interfaces)
            k = end_index + 1
            continue
        k += 1
    out.append(text[pos:])
    return "".join(out), moved


def context_identifier(quoted):
    """The identifier that the compiler makes of a context name in double quotes (try2Name in Ampersand.Basics.Name):
    the letters and digits of the text, of which the first must be a letter. The name of a context is one part,
    because a context stands in no other context, so a dot is left out like any other character."""
    ident = "".join(c for c in quoted if c.isalnum())
    if not ident or not ident[0].isalpha():
        raise ValueError("cannot make an identifier of the context name " + '"' + quoted + '"')
    return ident


GAP = r'(?:\s|--[^\n]*)+'
HEADER = re.compile(
    r'^(?P<indent>[ \t]*)(?P<prefix>(?:TRANSACTIONAL\s+)?(?:INTERFACE|API)\s+)'
    r'(?P<name>"[^"]*"|[A-Za-z_][\w.]*)'
    r'(?P<label>' + GAP + r'LABEL\s+(?:"[^"]*"|[^\s:]+))?'
    r'(?P<roles>' + GAP + r'FOR\s+[^:]*?)?'
    r'(?P<colon>(?:\s|--[^\n]*)*:)',
    re.S,
)


def split_interface(ifc_text, ctx_name):
    """Turn an interface written inside a block into its declaration and its use."""
    # Strip a common indentation of the interface, so that the declaration starts in the first column.
    lines = ifc_text.split("\n")
    indents = [len(l) - len(l.lstrip()) for l in lines if l.strip()]
    cut = min(indents) if indents else 0
    lines = [l[cut:] if len(l) >= cut else l.lstrip() for l in lines]
    # Comment lines above the header stay above the declaration.
    leading = []
    while lines and (lines[0].strip() == "" or lines[0].lstrip().startswith("--")):
        leading.append(lines.pop(0))
    body = "\n".join(lines)
    m = HEADER.match(body)
    if not m:
        raise ValueError("cannot read the header of this interface:\n" + ifc_text)
    name = m.group("name")
    roles = (m.group("roles") or "").strip()
    declaration = m.group("prefix") + name + (m.group("label") or "") + m.group("colon") + body[m.end():]
    declaration = declaration.rstrip() + "\n"
    use = "INTERFACE " + name + " ON " + ctx_name + ((" " + " ".join(roles.split())) if roles else "") + "\n"
    return "".join(l + "\n" for l in leading) + declaration + use


def script_files(paths):
    """The files to rewrite: every file given, and every .adl and .ifc file below a directory given."""
    import os
    for p in paths:
        if os.path.isdir(p):
            for root, _, names in os.walk(p):
                for n in sorted(names):
                    if n.endswith((".adl", ".ifc")):
                        yield os.path.join(root, n)
        else:
            yield p


def main(argv):
    check = "--check" in argv
    files = list(script_files(a for a in argv if a != "--check"))
    changed = 0
    for f in files:
        # Read the bytes as they are, so that a file with Windows line endings keeps them.
        with open(f, encoding="utf-8", newline="") as h:
            raw = h.read()
        crlf = "\r\n" in raw
        text = raw.replace("\r\n", "\n")
        try:
            new, moved = convert(text)
        except ValueError as err:
            print(f"{f}: left as it is, {err}", file=sys.stderr)
            continue
        # The interfaces leave blank lines behind in their block.
        new = re.sub(r"\n[ \t]*\n(?:[ \t]*\n)+", "\n\n", new)
        if moved:
            changed += 1
            if check:
                print(f"{f}: {moved} interface(s) inside a CONTEXT block")
            else:
                with open(f, "w", encoding="utf-8", newline="") as h:
                    h.write(new.replace("\n", "\r\n") if crlf else new)
                print(f"{f}: moved {moved} interface(s)")
    return 1 if check and changed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
