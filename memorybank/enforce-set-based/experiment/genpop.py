"""Write the population of inGroup and tag for N items in groups of size g, as SQL.

Usage: genpop.py N g
Every item has one tag; the tag of item i contains a ';' when i is divisible by 7,
unless the environment variable SEMICOLON is 0. The compiler before issue #1762 stops on
such a tag, so the comparison of the two compilers uses a population without them.
"""
import os
import sys

n, g = int(sys.argv[1]), int(sys.argv[2])



SEMICOLON = os.environ.get("SEMICOLON", "1") != "0"


def tag(i):
    return f"t{i};x" if SEMICOLON and i % 7 == 0 else f"t{i}"


print("SET autocommit=0;")
for start in range(0, n, 5000):
    r = range(start, min(n, start + 5000))
    print('INSERT INTO "Item" ("Item","inGroup") VALUES ' + ",".join(f"('i{i}','g{i // g}')" for i in r) + ";")
    print('INSERT INTO "tag_af14bef" ("Item","Tag") VALUES ' + ",".join(f"('i{i}','{tag(i)}')" for i in r) + ";")
print("COMMIT;")
