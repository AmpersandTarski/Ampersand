"""Print the pairs of sameGroup and tagged from an export of the prototype, sorted, one per line."""
import json
import sys

data = json.load(open(sys.argv[1]))
rows = []
for rel in data.get("links", data if isinstance(data, list) else []):
    name = rel.get("relation", rel.get("name", ""))
    base = name.split("[")[0]
    if base in ("sameGroup", "tagged"):
        for link in rel.get("links", []):
            rows.append(f"{base}\t{link['src']}\t{link['tgt']}")
print("\n".join(sorted(rows)))
