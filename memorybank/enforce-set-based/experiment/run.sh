#!/bin/bash
# End-to-end experiment of issue #1762 on one size, with one compiler.
# Usage: run.sh old|new N g OUTDIR
#   old: the compiler in the framework image (v6.1.1, pair by pair)
#   new: the compiler built in the worktree of the branch (set-based ENFORCE)
# Needs the stack enfx (test/runtime-stack.compose.yaml of the framework worktree, port 9762).
set -euo pipefail
WHICH=$1; N=$2; G=$3; OUT=$4
HERE=$(cd "$(dirname "$0")" && pwd)
FW=${FW:-/Users/stef/git/PrototypeFramework-1762}
AMP=${AMP:-/Users/stef/git/Ampersand-1762}
URL=http://localhost:9762
mkdir -p "$OUT"
now() { python3 -c 'import time;print(f"{time.time():.3f}")'; }
since() { python3 -c "print(f'{$(now)-$1:.2f}')"; }
sql() { docker exec -i enfx-db mariadb -uroot -pampersand --batch --skip-column-names "$@"; }

# Both ways get the same PHP limits: the old one holds every violation in memory, and the
# export of a million pairs is one response, so the default of 128 MB is too small for either.
docker exec enfx-prototype sh -c 'printf "memory_limit=4G\nmax_execution_time=0\n" > /usr/local/etc/php/conf.d/zz-enf1762.ini && apachectl graceful' 2>/dev/null
cp "$HERE/EnforceBulk.adl" "$FW/.enf1762/EnforceBulk.adl"
rm -f "$FW"/backend/generics/*.json "$FW"/backend/generics/database.sql
if [ "$WHICH" = old ]; then
  docker exec enfx-prototype ampersand proto --no-frontend /var/www/.enf1762/EnforceBulk.adl --proto-dir /var/www/backend >/dev/null
else
  (cd "$AMP" && stack exec ampersand -- proto --no-frontend "$FW/.enf1762/EnforceBulk.adl" --proto-dir "$FW/backend") >/dev/null
fi
docker exec enfx-prototype sh -c 'mkdir -p /var/www/html && cp -r /var/www/backend/public/. /var/www/html/'
curl -sS -f "$URL/api/v1/admin/installer?ignoreInvariantRules=true" >/dev/null
DB=$(sql -e "SHOW DATABASES" | grep -iv "information_schema\|performance_schema\|^mysql$\|^sys$" | head -1)
python3 "$HERE/genpop.py" "$N" "$G" | { echo "SET SESSION sql_mode='ANSI,TRADITIONAL';"; cat; } | sql "$DB"

run_ee() { # $1 = label
  local s code; s=$(now)
  code=$(curl -sS -o "$OUT/$1.json" -w '%{http_code}' --max-time 7200 "$URL/api/v1/admin/execengine/run" || echo fail)
  echo "$1: execengine/run http $code in $(since $s) s"
}
export_pairs() { # $1 = label
  curl -sS -f --max-time 3600 "$URL/api/v1/admin/exporter/export/all" -o "$OUT/$1-export.json"
  python3 "$HERE/pairs.py" "$OUT/$1-export.json" > "$OUT/$1-pairs.txt"
  echo "$1: $(grep -c '^sameGroup' "$OUT/$1-pairs.txt") sameGroup, $(grep -c '^tagged' "$OUT/$1-pairs.txt") tagged, $(grep '^tagged' "$OUT/$1-pairs.txt" | grep -c ';') tagged with ';'"
}
violations() { # $1 = label
  curl -sS --max-time 3600 "$URL/api/v1/admin/ruleengine/evaluate/all" -o "$OUT/$1-evaluate.json" || true
  echo "$1: evaluate/all: $(python3 -c "import json,sys
try:
  d=json.load(open('$OUT/$1-evaluate.json'))
except Exception as e:
  print('unreadable', e); sys.exit()
print(json.dumps(d)[:300])")"
}

echo "== $WHICH N=$N g=$G db=$DB"
run_ee step2
export_pairs step2
GROUPS=$(( (N + G - 1) / G ))
echo "SET SESSION sql_mode='ANSI,TRADITIONAL'; UPDATE \"Item\" SET \"inGroup\"=CONCAT('g', MOD(FLOOR(CAST(SUBSTRING(\"Item\",2) AS INTEGER)/$G)+1, $GROUPS)) WHERE MOD(CAST(SUBSTRING(\"Item\",2) AS INTEGER),10)=0" | sql "$DB"
run_ee step3
export_pairs step3
violations step4
