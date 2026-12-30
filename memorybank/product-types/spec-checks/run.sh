#!/bin/bash
# Check ProductTypes.adl against the populations in this directory.
# An accepted population violates no rule; a refused one violates the rule named here, and the check says so.
# Usage: ./run.sh            (uses the released compiler image)
#        AMPERSAND=<binary> ./run.sh
dir=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$dir/../../.." && pwd)
img=ampersandtarski/ampersand:v6.10.1
check() {
  if [ -n "$AMPERSAND" ]; then (cd "$dir" && "$AMPERSAND" check "$1" 2>&1)
  else docker run --rm --platform linux/amd64 -v "$root":/work -w /work/memorybank/product-types/spec-checks \
         --entrypoint /bin/ampersand "$img" check "$1" 2>&1
  fi
}
expect() { # file, and the text that the output must contain ("" for an accepted population)
  out=$(check "$1.adl"); code=$?
  rules=$(echo "$out" | grep -o 'violations\{0,1\} of RULE [^:]*\|PropertyRule for [A-Z]*_[^ ]*' | sort -u | wc -l | tr -d ' ')
  if [ -z "$2" ]; then
    [ $code -eq 0 ] && echo "ok    $1: accepted" || { echo "FAIL  $1: expected acceptance, exit $code"; echo "$out" | head -8; fail=1; }
  else
    if [ $code -ne 0 ] && echo "$out" | grep -q "$2"; then echo "ok    $1: refused by $2 ($rules rule(s) violated)"
    else echo "FAIL  $1: expected a violation of $2, exit $code"; echo "$out" | head -8; fail=1; fi
  fi
}
fail=0
expect shortage ""
expect unit ""
expect purchases ""
expect component-not-total FormalAmpersand.ComponentTotal
expect component-on-other-source FormalAmpersand.ComponentSource
expect duplicate-component-name FormalAmpersand.ComponentNames
expect product-type-without-identity FormalAmpersand.IdentityOfProductTypes
expect components-without-product-type FormalAmpersand.ComponentsOfProductTypes
expect src-on-wrong-concept FormalAmpersand.SRCOnSource
expect third-component FormalAmpersand.ViolationComponents
expect shared-violation-type "INJ_FormalAmpersand.violationType"
expect regress FormalAmpersand.NoViolationTypeOfItsRules
expect rule-without-violation-type FormalAmpersand.ViolationTypeOfEveryOtherRule
expect signal-to-role-concept FormalAmpersand.PlacementTarget
expect signal-role-without-maintains FormalAmpersand.SignalsMaintains
exit $fail
