#!/bin/bash
# Hand measurement for issue #1762: the violation queries of the Compute rules of
# EnforceBulk.adl, on their own and as set-based INSERT/DELETE, at one size.
# Usage: handsql.sh N g GENERICS_DIR   (container enf1762-db must run)
set -euo pipefail
N=$1; G=$2; GEN=$3
HERE=$(cd "$(dirname "$0")" && pwd)
DB=enfbulk
q() { docker exec -i enf1762-db mariadb -uroot -proot --batch --skip-column-names "$@"; }
conj() { python3 -c "import json,sys;print([c['violationsSQL'] for c in json.load(open('$GEN/conjuncts.json')) if c['id']=='$1'][0])"; }
# The Compute conjuncts of sameGroup and tagged, found by their rule labels
ids=$(python3 - "$GEN" <<'PY'
import json,sys
g=sys.argv[1]
r=json.load(open(g+'/rules.json'))
out={}
for x in r['invariants']+r['signals']:
    l=x['label']
    for rel in ('sameGroup','tagged'):
        if l.startswith('Compute '+rel+'['):
            op='ins' if 'using InsPair' in l else 'del'
            out[rel+'_'+op]=x['conjunctIds'][0]
print(' '.join(f"{k}={v}" for k,v in sorted(out.items())))
PY
)
eval "$ids"
SQLMODE="SET SESSION sql_mode='ANSI,TRADITIONAL';"
now() { python3 -c 'import time;print(time.time())'; }
t() { local s e; s=$(now); "$@" >/dev/null; e=$(now); python3 -c "print(f'{$e-$s:.2f}')"; }

q -e "DROP DATABASE IF EXISTS $DB; CREATE DATABASE $DB"
{ echo "$SQLMODE"; cat "$GEN/database.sql"; } | q $DB
python3 "$HERE/genpop.py" "$N" "$G" | { echo "$SQLMODE"; cat; } | q $DB

run() { echo "$SQLMODE $1" | q $DB; }
fill() { # $1 = relation, $2 = conjunct id, $3 = src col, $4 = tgt col
  run "CREATE TEMPORARY TABLE v AS $(conj $2); INSERT INTO \"$1\" (\"$3\",\"$4\") SELECT src,tgt FROM v; SELECT ROW_COUNT();"; }
clean() {
  run "CREATE TEMPORARY TABLE v AS $(conj $2); DELETE r FROM \"$1\" AS r JOIN v ON r.\"$3\"=v.src AND r.\"$4\"=v.tgt; SELECT ROW_COUNT();"; }
count() { run "SELECT COUNT(*) FROM ($(conj $1)) AS x"; }

echo "size N=$N g=$G"
echo "violations sameGroup ins: $(count $sameGroup_ins) in $(t count $sameGroup_ins) s"
echo "violations tagged ins:    $(count $tagged_ins) in $(t count $tagged_ins) s"
echo "violations sameGroup del (after fill): timed below"
echo "fill sameGroup: $(t fill sameGroup $sameGroup_ins SrcItem TgtItem) s"
echo "fill tagged:    $(t fill tagged $tagged_ins Item Tag) s"
echo "pairs: sameGroup $(run 'SELECT COUNT(*) FROM "sameGroup"') expected $((N*(G-1))), tagged $(run 'SELECT COUNT(*) FROM "tagged"')"
echo "remaining violations after fill: $(count $sameGroup_ins) $(count $sameGroup_del) $(count $tagged_ins) $(count $tagged_del)"
echo "tags with ';' in tagged: $(run "SELECT COUNT(*) FROM \"tagged\" WHERE \"Tag\" LIKE '%;%'")"
GROUPS=$(( (N + G - 1) / G ))
run "UPDATE \"Item\" SET \"inGroup\"=CONCAT('g', MOD(FLOOR(CAST(SUBSTRING(\"Item\",2) AS INTEGER)/$G)+1, $GROUPS)) WHERE MOD(CAST(SUBSTRING(\"Item\",2) AS INTEGER),10)=0"
echo "after moving 10%: violations $(count $sameGroup_ins) $(count $sameGroup_del) $(count $tagged_ins) $(count $tagged_del)"
echo "del-violation queries alone: sameGroup $(t count $sameGroup_del) s, tagged $(t count $tagged_del) s; ins: $(t count $sameGroup_ins) s, $(t count $tagged_ins) s"
echo "cleanup sameGroup: $(t clean sameGroup $sameGroup_del SrcItem TgtItem) s, fill $(t fill sameGroup $sameGroup_ins SrcItem TgtItem) s"
echo "cleanup tagged:    $(t clean tagged $tagged_del Item Tag) s, fill $(t fill tagged $tagged_ins Item Tag) s"
echo "remaining violations after step 3: $(count $sameGroup_ins) $(count $sameGroup_del) $(count $tagged_ins) $(count $tagged_del)"
