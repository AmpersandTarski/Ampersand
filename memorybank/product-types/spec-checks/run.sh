#!/bin/bash
# Check ProductTypes.adl and ViolationTypes.adl against the populations in this directory.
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
  names=$(echo "$out" | grep -o "violations\{0,1\} of RULE [^:]*" | sed "s/.*RULE FormalAmpersand.//" | sort -u | tr "\n" " ")
  rules=$(echo "$out" | grep -o 'violations\{0,1\} of RULE [^:]*\|PropertyRule for [A-Z]*_[^ ]*' | sort -u | wc -l | tr -d ' ')
  if [ -z "$2" ]; then
    [ $code -eq 0 ] && echo "ok    $1: accepted" || { echo "FAIL  $1: expected acceptance, exit $code"; echo "$out" | head -8; fail=1; }
  else
    if [ $code -ne 0 ] && echo "$out" | grep -q "$2"; then echo "ok    $1: refused by $2 ($rules rule(s) violated: $names)"
    else echo "FAIL  $1: expected a violation of $2, exit $code"; echo "$out" | head -8; fail=1; fi
  fi
}
fail=0
expect shortage ""
expect unit ""
expect purchases ""
expect shipping ""
expect checked ""
expect component-not-univalent FormalAmpersand.ComponentUnivalent
expect component-not-total FormalAmpersand.ComponentTotal
expect component-on-other-source FormalAmpersand.ComponentSource
expect duplicate-component-name FormalAmpersand.ComponentNames
expect components-without-product-type FormalAmpersand.ComponentsOfProductTypes
expect component-without-place FormalAmpersand.ComponentPlace
expect components-on-one-place FormalAmpersand.ComponentPlaces
expect product-type-without-identity FormalAmpersand.IdentityOfProductTypes
expect identity-without-product-type FormalAmpersand.IdentityOfProductTypes
expect identity-on-other-source FormalAmpersand.IdentitySource
expect identity-on-other-target FormalAmpersand.IdentityTarget
expect violation-type-not-a-product-type FormalAmpersand.ViolationTypeIsProductType
expect third-component FormalAmpersand.ViolationComponents
expect violation-type-without-src FormalAmpersand.ViolationSRC
expect violation-type-without-tgt FormalAmpersand.ViolationTGT
expect src-on-wrong-concept FormalAmpersand.SRCOnSource
expect tgt-on-wrong-concept FormalAmpersand.TGTOnTarget
expect src-and-tgt-swapped FormalAmpersand.SRCOnSource
expect src-and-tgt-swapped FormalAmpersand.TGTOnTarget
expect violation-type-not-a-violation FormalAmpersand.ViolationTypeIsaViolation
expect shared-violation-type "INJ_FormalAmpersand.violationType"
expect populates-other-concept FormalAmpersand.PopulatesViolationTypes
expect regress FormalAmpersand.NoViolationTypeOfItsRules
expect regress-property-rule FormalAmpersand.NoViolationTypeOfItsRules
expect regress-populating-rule FormalAmpersand.NoViolationTypeOfItsRules
expect rule-without-violation-type FormalAmpersand.ViolationTypeOfEveryOtherRule
expect signal-from-other-source FormalAmpersand.PlacementSource
expect signal-to-role-concept FormalAmpersand.PlacementTarget
expect signal-role-without-maintains FormalAmpersand.SignalsMaintains
exit $fail
