#!/usr/bin/env python3
"""Rewrite an Ampersand script with actors to the syntax of Ampersand 7 (proposal in memorybank/product-types/proposal.md).

Six things change in a script that uses actors (v6.7.x):

    ROLE Approver MAINTAINS approved TO src;region;approver      becomes
    ROLE Approver MAINTAINS approved
    SIGNAL approved TO SRC;region;approver

    VIOLATION OF approved                                         becomes   VIOL_approved
    src and tgt, the relations of a violation                     become    SRC and TGT
    ACTOR, the concept of users and work baskets                  becomes   Actor
    VIOLATION, the concept of all violations                      becomes   Violation
    liesWith without a signature                                  becomes   liesWith[Violation*Actor]

A violation lies with actors and with roles since Ampersand 7, so there are two relations liesWith;
the signature keeps the one that the script meant.

The statement `ROLE R MAINTAINS r` without `TO` stays as it is, so a script without actors does not change.
The role stays in a statement of its own, because the role decides which users may have the violation.

`src` and `tgt` are also names that a script gives to its own relations (FormalAmpersand does).
They are rewritten only in a file that uses actors (it has `VIOLATION OF` or `MAINTAINS ... TO`)
and that declares no relation `src` or `tgt` itself. Comments, purpose texts and strings stay as they are.

What the script does not decide is reported as a note:
a statement with several rules before `TO`, a rule name in quotes after `VIOLATION OF`,
and a file that keeps `src` or `tgt` although it uses actors.
The work basket of a rule, an actor with the name of the rule, no longer exists: a violation that the term after `TO`
places with nobody lies with the roles that maintain the rule. A script that names such an actor is rewritten by hand.

    scripts/signal-and-violation-types.py file.adl dir ...   rewrite the files in place (a directory: its .adl and .ifc files)
    scripts/signal-and-violation-types.py --check file ...   only report what would change (exit 1 if anything would)
"""

import os
import re
import sys

MASK = "\x00"


def masked(text):
    """The text with every comment, purpose text and string replaced by MASK, at the same positions."""
    out, i, n = [], 0, len(text)

    def blank(j):
        nonlocal i
        out.append("".join(c if c == "\n" else MASK for c in text[i:j]))
        i = j

    while i < n:
        if text.startswith("--", i):
            j = text.find("\n", i)
            blank(n if j < 0 else j)
        elif text.startswith("{+", i):
            j = text.find("+}", i + 2)
            blank(n if j < 0 else j + 2)
        elif text.startswith("{-", i):
            j = text.find("-}", i + 2)
            blank(n if j < 0 else j + 2)
        elif text[i] == '"':
            j = i + 1
            while j < n and text[j] != '"':
                j += 2 if text[j] == "\\" else 1
            blank(min(j + 1, n))
        else:
            out.append(text[i])
            i += 1
    return "".join(out)


HEAD = re.compile(r"^(?P<indent>[ \t]*)(?P<kw>ROLE|SERVICE)[ \t]+(?P<roles>[^\n]*?)[ \t]+MAINTAINS[ \t]+(?P<rules>[^\n]*?)[ \t]+(?P<to>TO)\b", re.M)
VIOLATION_OF = re.compile(r"\bVIOLATION\s+OF\s+(?P<rule>[A-Za-z_][A-Za-z0-9_]*|\S)")
PLAIN_NAME = re.compile(r"[A-Za-z_][A-Za-z0-9_]*")
SRC_TGT = re.compile(r"\b(src|tgt)\b")
ACTOR = re.compile(r"\bACTOR\b")
# The concept VIOLATION, and not the keyword of `VIOLATION OF r` or of the statement `VIOLATION (...)` after a rule.
VIOLATION = re.compile(r"\bVIOLATION\b(?!\s+OF\b)(?!\s*\()")
LIES_WITH = re.compile(r"\bliesWith\b(?!\s*\[)")
DECLARES_LIES_WITH = re.compile(r"\bRELATION\s+liesWith\s*\[|^\s*liesWith\s*::", re.M)
DECLARES_SRC_TGT = re.compile(r"\bRELATION\s+(src|tgt)\s*\[|^\s*(src|tgt)\s*::", re.M)


def rewrite(text):
    """Return (new text, counts, notes)."""
    mask = masked(text)
    edits, notes = [], []
    counts = {"SIGNAL": 0, "VIOL_": 0, "SRC/TGT": 0, "Actor": 0, "Violation": 0, "liesWith": 0}

    def line(pos):
        return text.count("\n", 0, pos) + 1

    for m in HEAD.finditer(mask):
        rules = text[m.start("rules"):m.end("rules")]
        if "," in mask[m.start("rules"):m.end("rules")]:
            notes.append(f"line {line(m.start())}: several rules before TO, not rewritten")
            continue
        head = text[m.start():m.end("rules")]
        edits.append((m.start(), m.end("to"), f"{head}\n{m.group('indent')}SIGNAL {rules} TO"))
        counts["SIGNAL"] += 1

    for m in VIOLATION_OF.finditer(mask):
        rule = m.group("rule")
        name = PLAIN_NAME.match(rule)
        if not name:
            notes.append(f"line {line(m.start())}: rule name after VIOLATION OF is not a plain name, not rewritten")
            continue
        edits.append((m.start(), m.start("rule") + name.end(), "VIOL_" + name.group(0)))
        counts["VIOL_"] += 1

    uses_actors = bool(edits) or bool(HEAD.search(mask))
    # A script that names liesWith without declaring it means the relation of the compiler.
    if not DECLARES_LIES_WITH.search(mask):
        for m in LIES_WITH.finditer(mask):
            edits.append((m.start(), m.end(), "liesWith[Violation*Actor]"))
            counts["liesWith"] += 1
    # ACTOR is no keyword in v6.7.x, so every ACTOR outside a comment or a string is the concept.
    for m in ACTOR.finditer(mask):
        edits.append((m.start(), m.end(), "Actor"))
        counts["Actor"] += 1
    for m in VIOLATION.finditer(mask):
        edits.append((m.start(), m.end(), "Violation"))
        counts["Violation"] += 1
    if SRC_TGT.search(mask):
        if uses_actors and not DECLARES_SRC_TGT.search(mask):
            for m in SRC_TGT.finditer(mask):
                edits.append((m.start(), m.end(), m.group(0).upper()))
                counts["SRC/TGT"] += 1
        elif uses_actors:
            notes.append("uses actors and declares a relation src or tgt itself: src and tgt not rewritten")

    edits.sort()
    for (_, end, _), (start, _, _) in zip(edits, edits[1:]):
        if start < end:
            raise ValueError("overlapping rewrites")
    for start, end, new in reversed(edits):
        text = text[:start] + new + text[end:]
    return text, counts, notes


def script_files(args):
    for arg in args:
        if os.path.isdir(arg):
            for root, _, names in os.walk(arg):
                for name in sorted(names):
                    if name.endswith((".adl", ".ifc")):
                        yield os.path.join(root, name)
        else:
            yield arg


def main(argv):
    check = "--check" in argv
    total = {"SIGNAL": 0, "VIOL_": 0, "SRC/TGT": 0, "Actor": 0, "Violation": 0, "liesWith": 0}
    changed = 0
    for path in script_files(a for a in argv if a != "--check"):
        with open(path, encoding="utf-8") as f:
            old = f.read()
        new, counts, notes = rewrite(old)
        for note in notes:
            print(f"{path}: note: {note}")
        if new == old:
            continue
        changed += 1
        for key, value in counts.items():
            total[key] += value
        print(f"{path}: " + ", ".join(f"{value} {key}" for key, value in counts.items() if value))
        if not check:
            with open(path, "w", encoding="utf-8") as f:
                f.write(new)
    print(f"{changed} file(s) {'would change' if check else 'changed'}: " + ", ".join(f"{v} {k}" for k, v in total.items()))
    return 1 if check and changed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
