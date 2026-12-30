#!/usr/bin/env python3
"""Report the product types that Ampersand scripts write by hand (proposal in memorybank/product-types/proposal.md).

A product type written by hand is a concept with an identity rule over relations that are univalent and total:

    RELATION order[Shortage*Order] [UNI,TOT]
    RELATION product[Shortage*Product] [UNI,TOT]
    IDENT Shortage : Shortage (order, product)

In Ampersand 7 that is `CONCEPT Shortage (order : Order, product : Product)`.
This script reads every IDENT statement and reports whether it is such a product type.
It changes nothing. An IDENT is a candidate when every segment is the name of a relation that the same file
declares from the concept of the IDENT, with the properties UNI and TOT.
Otherwise the report gives the reason, so that a person or an agent can decide.

    scripts/product-type-candidates.py file.adl dir ...
"""

import importlib.util
import os
import re
import sys

_spec = importlib.util.spec_from_file_location("rewrite", os.path.join(os.path.dirname(__file__), "signal-and-violation-types.py"))
_rewrite = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_rewrite)
masked, script_files = _rewrite.masked, _rewrite.script_files

NAME = r"[A-Za-z_][A-Za-z0-9_.]*"
# RELATION r[A*B] [UNI,TOT]   and the older form   r :: A * B [UNI,TOT]
RELATION = re.compile(
    rf"(?:\bRELATION\s+(?P<n1>{NAME})\s*\[\s*(?P<s1>{NAME})\s*\*\s*(?P<t1>{NAME})\s*\]"
    rf"|^\s*(?P<n2>{NAME})\s*::\s*(?P<s2>{NAME})\s*(?:\*|->)\s*(?P<t2>{NAME}))"
    r"(?P<props>\s*\[[A-Z,\s]*\])?",
    re.M,
)
IDENT = re.compile(rf"\bIDENT\s+(?:(?P<label>{NAME})\s*:\s*)?(?P<concept>{NAME})\s*\((?P<segments>[^)]*)\)")


def report(path):
    with open(path, encoding="utf-8") as f:
        mask = masked(f.read())
    relations = {}
    for m in RELATION.finditer(mask):
        name, source, target = (m.group("n1") or m.group("n2")), (m.group("s1") or m.group("s2")), (m.group("t1") or m.group("t2"))
        props = set(re.findall(r"[A-Z]+", m.group("props") or ""))
        if "->" in m.group(0) or "MAP" in props:
            props = (props - {"MAP"}) | {"UNI", "TOT"}
        relations.setdefault((name, source), []).append((target, props))
    rows = []
    for m in IDENT.finditer(mask):
        concept = m.group("concept")
        line = mask.count("\n", 0, m.start()) + 1
        # A segment may carry its signature: name[A*B] is the relation name.
        segments = [re.sub(rf"^({NAME})\s*\[[^\]]*\]$", r"\1", s.strip()) for s in m.group("segments").split(",")]
        reasons, components = [], []
        for seg in segments:
            if not re.fullmatch(NAME, seg):
                reasons.append(f"segment `{seg.replace(chr(0), '?')}` is a term, not a relation name")
            elif (seg, concept) not in relations:
                reasons.append(f"relation {seg}[{concept}*...] is not declared in this file")
            else:
                target, props = relations[(seg, concept)][0]
                missing = {"UNI", "TOT"} - props
                if missing:
                    reasons.append(f"{seg} lacks {','.join(sorted(missing))}")
                else:
                    extra = props - {"UNI", "TOT"}
                    components.append(f"{seg} : {target}" + (f" (also {','.join(sorted(extra))})" if extra else ""))
        if reasons:
            rows.append((path, line, concept, "no", "; ".join(reasons)))
        else:
            rows.append((path, line, concept, "yes", f"CONCEPT {concept} ({', '.join(components)})"))
    return rows


def main(argv):
    rows = [row for path in script_files(argv) for row in report(path)]
    for path, line, concept, verdict, detail in rows:
        print(f"{path}:{line}: {concept}: {verdict}: {detail}")
    yes = sum(1 for r in rows if r[3] == "yes")
    print(f"{len(rows)} IDENT statement(s): {yes} product type(s) written by hand, {len(rows) - yes} other")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
