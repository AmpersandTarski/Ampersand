#!/usr/bin/env python3
"""Write the populations that check ProductTypes.adl, from a compact description.

The .adl files in this directory are generated: change this file and run it, then run.sh.
"""
import pathlib
out = pathlib.Path(__file__).parent
FA = "FormalAmpersand."
SIG = {  # relation -> (source, target)
 "isProductType": ("Concept", "Concept"), "component": ("Concept", "Relation"),
 "identity": ("Concept", "Rule"), "violationType": ("Rule", "Concept"),
 "populates": ("Rule", "Concept"), "isa": ("Concept", "Concept"),
 "cname": ("Concept", "ConceptName"), "rname": ("Relation", "RelationName"),
 "source": ("Relation", "Concept"), "target": ("Relation", "Concept"),
 "prop": ("Relation", "Property"), "formalTerm": ("Rule", "Term"),
 "sign": ("Term", "Signature"), "src": ("Signature", "Concept"), "tgt": ("Signature", "Concept"),
 "propertyRule": ("Relation", "PropertyRule"), "maintains": ("Role", "Rule"),
 "placement": ("Rule", "Term"), "signals": ("Role", "Rule"),
 "sequenceNr": ("Relation", "SequenceNumber"),
}
REAL = {"cname": "name", "rname": "name"}
def pop(rel, pairs):
    s, t = SIG[rel]
    form = '("%s", %s)' if t == "SequenceNumber" else '("%s", "%s")'
    body = " ; ".join(form % p for p in pairs)
    return "POPULATION %s%s[%s%s*%s%s] CONTAINS\n  [ %s ]" % (FA, REAL.get(rel, rel), FA, s, FA, t, body)
places = {}
def placed(pops):
    """Every component gets a place in its list, unless the population gives the places itself."""
    if any(r == "sequenceNr" for r, _ in pops):
        return pops
    nrs = []
    for r, ps in pops:
        if r == "component":
            for t, c in ps:
                places[t] = places.get(t, -1) + 1
                nrs.append((c, places[t]))
    return pops + ([("sequenceNr", nrs)] if nrs else [])
def write(name, comment, include, pops):
    pops = placed(pops)
    lines = ["CONTEXT FormalAmpersand IN ENGLISH"]
    lines += ["-- " + c for c in comment]
    lines += ['INCLUDE "%s"' % include, ""]
    lines += [pop(r, ps) for r, ps in pops if ps]
    lines += ["ENDCONTEXT", ""]
    (out / (name + ".adl")).write_text("\n".join(lines))
SPEC = "../../../AmpersandData/FormalAmpersand/ViolationTypes.adl"
def viol(rule, vt, on_src, on_tgt, with_targets=True, product_type=True, components=("SRC", "TGT"), isa=True):
    """The violation type vt of a rule, with its components, its identity rule and its specialisation."""
    idr, tm, sg = "identity of " + vt, "term of identity of " + vt, "[%s*%s]" % (vt, vt)
    rels = [(c + "@" + vt, c) for c in components]
    p = [("violationType", [(rule, vt)]),
         ("component", [(vt, r) for r, _ in rels]), ("rname", rels),
         ("source", [(r, vt) for r, _ in rels]),
         ("prop", [(r, q) for r, _ in rels for q in ("UNI", "TOT")]),
         ("identity", [(vt, idr)]), ("formalTerm", [(idr, tm)]), ("sign", [(tm, sg)]),
         ("src", [(sg, vt)]), ("tgt", [(sg, vt)]),
         ("cname", [("Violation", "Violation")])]
    if product_type:
        p.append(("isProductType", [(vt, vt)]))
    if isa:
        p.append(("isa", [(vt, "Violation")]))
    if with_targets:
        on = {"SRC": on_src, "TGT": on_tgt}
        p.append(("target", [(r, on[c]) for r, c in rels]))
    return p
shortage = [
 ("isProductType", [("Shortage", "Shortage")]),
 ("component", [("Shortage", "order"), ("Shortage", "product")]),
 ("rname", [("order", "order"), ("product", "product")]),
 ("source", [("order", "Shortage"), ("product", "Shortage")]),
 ("target", [("order", "Order"), ("product", "Product")]),
 ("prop", [("order", "UNI"), ("order", "TOT"), ("product", "MAP")]),
 ("identity", [("Shortage", "identity of Shortage")]),
 ("formalTerm", [("identity of Shortage", "order;order~ /\\\\ product;product~ |- I[Shortage]")]),
 ("sign", [("order;order~ /\\\\ product;product~ |- I[Shortage]", "[Shortage*Shortage]")]),
 ("src", [("[Shortage*Shortage]", "Shortage")]), ("tgt", [("[Shortage*Shortage]", "Shortage")]),
] + viol("identity of Shortage", "VIOL_identityOfShortage", "Shortage", "Shortage")
write("shortage", ["Accepted. CONCEPT Shortage (order : Order, product : Product), in which product is declared with MAP.",
  "The identity rule of Shortage is a rule, so it has a violation type; the identity rule of that violation type has none."], SPEC, shortage)
unit = [
 ("isProductType", [("X", "X")]), ("identity", [("X", "identity of X")]),
 ("formalTerm", [("identity of X", "V[X*X] |- I[X]")]), ("sign", [("V[X*X] |- I[X]", "[X*X]")]),
 ("src", [("[X*X]", "X")]), ("tgt", [("[X*X]", "X")]),
] + viol("identity of X", "VIOL_identityOfX", "X", "X")
write("unit", ["Accepted. CONCEPT X (), a product type without components. It has an identity rule, V[X*X] |- I[X]."], SPEC, unit)
base = [
 ("formalTerm", [("approved", "I[Request] |- approvedBy;approvedBy~")]),
 ("sign", [("I[Request] |- approvedBy;approvedBy~", "[Request*Request]"), ("SRC;department;head", "[VIOL_approved*Actor]")]),
 ("src", [("[Request*Request]", "Request")]),
 ("tgt", [("[Request*Request]", "Request")]),
 ("propertyRule", [("SRC@VIOL_approved", "UNI of SRC@VIOL_approved"), ("TGT@VIOL_approved", "TOT of TGT@VIOL_approved")]),
 ("populates", [("insert VIOL_approved", "VIOL_approved"), ("delete VIOL_approved", "VIOL_approved")]),
 ("maintains", [("Approver", "approved")]),
 ("placement", [("approved", "SRC;department;head")]),
 ("cname", [("Actor", "Actor"), ("Role", "Role")]),
] + viol("approved", "VIOL_approved", None, None, with_targets=False)
write("purchases-base", ["Not checked by itself: the rule approved of Purchases.adl with its violation type and SIGNAL approved TO SRC;department;head,",
  "without the targets of SRC and TGT and without the source and the target of the term after TO. Every other file about Purchases adds those."], SPEC, base)
good_targets = ("target", [("SRC@VIOL_approved", "Request"), ("TGT@VIOL_approved", "Request")])
good_actor = ("tgt", [("[VIOL_approved*Actor]", "Actor")])
good_start = ("src", [("[VIOL_approved*Actor]", "VIOL_approved")])
write("purchases", ["Accepted. RULE approved : I[Request] |- approvedBy;approvedBy~ with ROLE Approver MAINTAINS approved",
  "and SIGNAL approved TO SRC;department;head. The rules of VIOL_approved have no violation type."], "purchases-base.adl", [good_targets, good_actor, good_start])
write("src-on-wrong-concept", ["Refused by SRCOnSource: SRC of VIOL_approved gives a Department, and the source of the rule is Request."],
  "purchases-base.adl", [("target", [("SRC@VIOL_approved", "Department"), ("TGT@VIOL_approved", "Request")]), good_actor, good_start])
write("signal-to-role-concept", ["Refused by PlacementTarget: the term after TO ends at the concept Role instead of Actor."],
  "purchases-base.adl", [good_targets, good_start, ("tgt", [("[VIOL_approved*Actor]", "Role")])])
write("shared-violation-type", ["Refused by the injectivity of violationType: the rules approved and checked have one violation type."],
  "purchases.adl", [("violationType", [("checked", "VIOL_approved")])])
write("regress", ["Refused by NoViolationTypeOfItsRules: the identity rule of VIOL_approved has a violation type itself."],
  "purchases.adl", viol("identity of VIOL_approved", "VIOL_identityOfVIOL_approved", "VIOL_approved", "VIOL_approved"))
write("rule-without-violation-type", ["Refused by ViolationTypeOfEveryOtherRule: the rule checked, which a role maintains, has no violation type."],
  "purchases.adl", [("maintains", [("Approver", "checked")])])
write("third-component", ["Refused by ViolationComponents: VIOL_approved has a component named day next to SRC and TGT."],
  "purchases.adl", [("component", [("VIOL_approved", "day@VIOL_approved")]), ("rname", [("day@VIOL_approved", "day")]),
   ("source", [("day@VIOL_approved", "VIOL_approved")]), ("target", [("day@VIOL_approved", "Date")]), ("prop", [("day@VIOL_approved", "MAP")])])
write("signal-role-without-maintains", ["Refused by SignalsMaintains: SIGNAL approved TO ROLE Manager without the pair in maintains."],
  "purchases.adl", [("signals", [("Manager", "approved")])])
write("component-not-total", ["Refused by ComponentTotal: the component day of Shortage has UNI and lacks TOT."],
  "shortage.adl", [("component", [("Shortage", "day")]), ("rname", [("day", "day")]), ("source", [("day", "Shortage")]),
   ("target", [("day", "Date")]), ("prop", [("day", "UNI")])])
write("component-on-other-source", ["Refused by ComponentSource: the relation owner[Person*Order] is listed as a component of Shortage."],
  "shortage.adl", [("component", [("Shortage", "owner")]), ("rname", [("owner", "owner")]), ("source", [("owner", "Person")]),
   ("target", [("owner", "Order")]), ("prop", [("owner", "MAP")])])
write("duplicate-component-name", ["Refused by ComponentNames: CONCEPT Shortage (order : Order, product : Product, order : Product)."],
  "shortage.adl", [("component", [("Shortage", "order2")]), ("rname", [("order2", "order")]), ("source", [("order2", "Shortage")]),
   ("target", [("order2", "Product")]), ("prop", [("order2", "MAP")])])
write("product-type-without-identity", ["Refused by IdentityOfProductTypes: the product type Y has no identity rule."],
  "shortage.adl", [("isProductType", [("Y", "Y")])])
write("components-without-product-type", ["Refused by ComponentsOfProductTypes: Order has a component and is not a product type."],
  "shortage.adl", [("component", [("Order", "customer")]), ("rname", [("customer", "customer")]), ("source", [("customer", "Order")]),
   ("target", [("customer", "Person")]), ("prop", [("customer", "MAP")])])
write("signal-from-other-source", ["Refused by PlacementSource: the term after TO starts at Request instead of the violation type of the rule."],
  "purchases-base.adl", [good_targets, good_actor, ("src", [("[VIOL_approved*Actor]", "Request")])])

# A rule of which the source and the target differ, so that SRC and TGT cannot change places unnoticed.
shipping = [
 ("formalTerm", [("complete", "ordered |- delivered")]), ("sign", [("ordered |- delivered", "[Order*Product]")]),
 ("src", [("[Order*Product]", "Order")]), ("tgt", [("[Order*Product]", "Product")]),
] + viol("complete", "VIOL_complete", None, None, with_targets=False)
write("shipping-base", ["Not checked by itself: the invariant RULE complete : ordered |- delivered, with signature [Order*Product],",
  "and its violation type without the targets of SRC and TGT."], SPEC, shipping)
write("shipping", ["Accepted. SRC of VIOL_complete gives an Order and TGT gives a Product."],
  "shipping-base.adl", [("target", [("SRC@VIOL_complete", "Order"), ("TGT@VIOL_complete", "Product")])])
write("src-and-tgt-swapped", ["Refused by SRCOnSource and by TGTOnTarget: SRC gives a Product and TGT gives an Order."],
  "shipping-base.adl", [("target", [("SRC@VIOL_complete", "Product"), ("TGT@VIOL_complete", "Order")])])
write("tgt-on-wrong-concept", ["Refused by TGTOnTarget: TGT of VIOL_complete gives an Order, and the target of the rule is Product."],
  "shipping-base.adl", [("target", [("SRC@VIOL_complete", "Order"), ("TGT@VIOL_complete", "Order")])])

# A second rule of Purchases, checked, of which the violation type lacks one thing at a time.
checked = [("formalTerm", [("checked", "I[Request] |- checkedBy;checkedBy~")]),
           ("sign", [("I[Request] |- checkedBy;checkedBy~", "[Request*Request]")])]
def lacking(name, comment, **switch):
    write(name, [comment], "purchases.adl", checked + viol("checked", "VIOL_checked", "Request", "Request", **switch))
lacking("checked", "Accepted. A second rule, checked, with a complete violation type.")
lacking("violation-type-not-a-product-type", "Refused by ViolationTypeIsProductType: VIOL_checked is not a product type.", product_type=False)
lacking("violation-type-without-src", "Refused by ViolationSRC: VIOL_checked has the component TGT only.", components=("TGT",))
lacking("violation-type-without-tgt", "Refused by ViolationTGT: VIOL_checked has the component SRC only.", components=("SRC",))
lacking("violation-type-not-a-violation", "Refused by ViolationTypeIsaViolation: VIOL_checked does not specialise Violation.", isa=False)
write("populates-other-concept", ["Refused by PopulatesViolationTypes: a rule populates Request, which is not a violation type."],
  "purchases.adl", [("populates", [("insert VIOL_approved", "Request")])])
write("regress-property-rule", ["Refused by NoViolationTypeOfItsRules: the property rule UNI of SRC of VIOL_approved has a violation type itself."],
  "purchases.adl", [("formalTerm", [("UNI of SRC@VIOL_approved", "SRC~;SRC |- I[Request]")]), ("sign", [("SRC~;SRC |- I[Request]", "[Request*Request]")])]
  + viol("UNI of SRC@VIOL_approved", "VIOL_UNI_SRC", "Request", "Request"))
write("regress-populating-rule", ["Refused by NoViolationTypeOfItsRules: a rule that populates VIOL_approved has a violation type itself."],
  "purchases.adl", [("formalTerm", [("insert VIOL_approved", "viol |- SRC~;TGT")]), ("sign", [("viol |- SRC~;TGT", "[Request*Request]")])]
  + viol("insert VIOL_approved", "VIOL_insert", "Request", "Request"))
write("component-not-univalent", ["Refused by ComponentUnivalent: the component day of Shortage has TOT and lacks UNI."],
  "shortage.adl", [("component", [("Shortage", "day")]), ("rname", [("day", "day")]), ("source", [("day", "Shortage")]),
   ("target", [("day", "Date")]), ("prop", [("day", "TOT")])])
def other_identity(name, comment, concept, sig, s, t, product_type=True):
    idr, tm = "identity of " + concept, "term of identity of " + concept
    write(name, [comment], "shortage.adl",
      ([("isProductType", [(concept, concept)])] if product_type else [])
      + [("identity", [(concept, idr)]), ("formalTerm", [(idr, tm)]), ("sign", [(tm, sig)]), ("src", [(sig, s)]), ("tgt", [(sig, t)])]
      + viol(idr, "VIOL_identityOf" + concept, s, t))
other_identity("identity-on-other-source", "Refused by IdentitySource: the term of the identity rule of the product type Y has the source Z.", "Y", "[Z*Y]", "Z", "Y")
other_identity("identity-on-other-target", "Refused by IdentityTarget: the term of the identity rule of the product type Y has the target Z.", "Y", "[Y*Z]", "Y", "Z")
other_identity("identity-without-product-type", "Refused by IdentityOfProductTypes: Order has an identity rule by this relation and is not a product type.", "Order", "[Order*Order]", "Order", "Order", product_type=False)
day = [("component", [("Shortage", "day")]), ("rname", [("day", "day")]), ("source", [("day", "Shortage")]),
       ("target", [("day", "Date")]), ("prop", [("day", "MAP")])]
write("component-without-place", ["Refused by ComponentPlace: the component day of Shortage has no place in the list of components."],
  "shortage.adl", day + [("sequenceNr", [])])
write("components-on-one-place", ["Refused by ComponentPlaces: the components day and order of Shortage are both the first of the list."],
  "shortage.adl", day + [("sequenceNr", [("day", 0)])])
