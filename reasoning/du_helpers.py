#!/usr/bin/env python3
"""Helper classes that let ROBOT/HermiT answer domain, range, disjointness and property-characteristic
questions about DU.owl through ordinary class classification, plus the step that turns the answers
back into axioms. reason-DU.sh drives both steps.

  generate DU.ofn DIR
      writes DIR/helpers-domain.ofn    domain-of:P  == P some owl:Thing            (one per property)
             DIR/helpers-range.ofn     range-of:P   == inverse(P) some owl:Thing   (one per property)
             DIR/helpers-together.ofn  together:R   <= every class in the tree of root R, and every
                                       class in a tree whose root is in no disjointness axiom
             DIR/helpers-KIND.ofn      KIND:P       <= a counterexample to P having the characteristic
                                       (KIND is one of the keys of CHARACTERISTIC_TESTS)

  results DU.ofn DIR OUTDIR
      reads ROBOT's classification of DU.owl merged with each helper file
          DIR/domain.ofn, DIR/range.ofn, DIR/together.ofn   SubClass and EquivalentClass generators
          DIR/KIND.log                                      ROBOT's log; lists the unsatisfiable classes
      and writes
          OUTDIR/DU-inferred-properties.ofn       ObjectPropertyDomain, ObjectPropertyRange and
                                                  characteristic axioms
          OUTDIR/DU-inferred-disjoint.ofn         one DisjointClasses axiom per class that has a parent
          OUTDIR/DU-inferred-disjoint-pairs.ofn.gz  every disjoint pair of classes as its own axiom

All ontology inputs must be OWL Functional Syntax with full IRIs (robot convert --format ofn).
"""
import collections
import gzip
import os
import re
import sys

PREFIX = "urn:du-helper:"
HEADER = "Prefix(owl:=<http://www.w3.org/2002/07/owl#>)\nOntology(<urn:du-helper:%s>\n"


# A property has the characteristic exactly when the class below is unsatisfiable: each class describes
# a counterexample. A and C are individuals that occur nowhere else, so they can stand for anything.
A = f"ObjectOneOf(<{PREFIX}a>)"
C = f"ObjectOneOf(<{PREFIX}c>)"
CHARACTERISTIC_TESTS = {
    "functional": "ObjectMinCardinality(2 P owl:Thing)",
    "inverse-functional": "ObjectMinCardinality(2 ObjectInverseOf(P) owl:Thing)",
    "irreflexive": "ObjectHasSelf(P)",
    "asymmetric": f"ObjectIntersectionOf({A} ObjectSomeValuesFrom(P ObjectSomeValuesFrom(P {A})))",
    "transitive": f"ObjectIntersectionOf({A} ObjectSomeValuesFrom(P ObjectSomeValuesFrom(P {C})) "
                  f"ObjectComplementOf(ObjectSomeValuesFrom(P {C})))",
    # Not a characteristic: unsatisfiable when no two P links can follow each other, in which case P is
    # transitive only vacuously and the OWL API generator leaves the axiom out.
    "chain": "ObjectSomeValuesFrom(P ObjectSomeValuesFrom(P owl:Thing))",
}


def parse(path):
    text = open(path, encoding="utf-8").read()
    classes = re.findall(r"^Declaration\(Class\(<([^>]+)>\)\)", text, re.M)
    props = re.findall(r"^Declaration\(ObjectProperty\(<([^>]+)>\)\)", text, re.M)
    sub = re.findall(r"^SubClassOf\(<([^>]+)> <([^>]+)>\)$", text, re.M)
    disjoint = [re.findall(r"<([^>]+)>", line) for line in re.findall(r"^DisjointClasses\((.*)\)$", text, re.M)]
    return classes, props, sub, disjoint


def forest(classes, sub):
    """Maps every class to the set of roots above it (a class is its own root when it has no parent)."""
    parents = collections.defaultdict(set)
    for child, parent in sub:
        if child != parent:
            parents[child].add(parent)
    roots = {}

    def roots_of(c, seen=()):
        if c not in roots:
            if c in seen:
                raise SystemExit("cycle in the class hierarchy at " + c)
            ps = parents.get(c)
            roots[c] = {c} if not ps else set().union(*(roots_of(p, seen + (c,)) for p in ps))
        return roots[c]

    for c in classes:
        roots_of(c)
    return roots


def generate(ofn, outdir):
    classes, props, sub, disjoint = parse(ofn)
    if not classes or not props:
        raise SystemExit(f"{ofn}: no classes or no object properties found; is it OFN with full IRIs?")
    if re.search(r"^(TransitiveObjectProperty|SubObjectPropertyOf\(ObjectPropertyChain)", open(ofn, encoding="utf-8").read(), re.M):
        # OWL 2 DL allows neither cardinality nor Self restrictions on such properties.
        raise SystemExit(f"{ofn}: has non-simple properties, which the characteristic helper classes cannot test")
    with open(f"{outdir}/helpers-domain.ofn", "w") as f:
        f.write(HEADER % "domain")
        for p in props:
            f.write(f"EquivalentClasses(<{PREFIX}domain-of:{p}> ObjectSomeValuesFrom(<{p}> owl:Thing))\n")
        f.write(")\n")
    with open(f"{outdir}/helpers-range.ofn", "w") as f:
        f.write(HEADER % "range")
        for p in props:
            f.write(f"EquivalentClasses(<{PREFIX}range-of:{p}> ObjectSomeValuesFrom(ObjectInverseOf(<{p}>) owl:Thing))\n")
        f.write(")\n")

    for kind, expression in CHARACTERISTIC_TESTS.items():
        with open(f"{outdir}/helpers-{kind}.ofn", "w") as f:
            f.write(HEADER % kind)
            for p in props:
                f.write(f"SubClassOf(<{PREFIX}{kind}:{p}> {expression.replace('P', '<' + p + '>')})\n")
            f.write(")\n")

    roots = forest(classes, sub)
    tree = collections.defaultdict(list)
    for c in classes:
        if len(roots[c]) != 1:
            raise SystemExit(f"{c} sits under {len(roots[c])} roots; the tree argument needs exactly one")
        tree[next(iter(roots[c]))].append(c)
    if len(disjoint) != 1:
        raise SystemExit(f"expected one DisjointClasses axiom, found {len(disjoint)}")
    disjoint_roots = disjoint[0]
    if not set(disjoint_roots) <= set(tree):
        raise SystemExit("a member of the DisjointClasses axiom is not a root of the hierarchy")
    free = sorted(c for r in tree if r not in set(disjoint_roots) for c in tree[r])
    with open(f"{outdir}/helpers-together.ofn", "w") as f:
        f.write(HEADER % "together")
        for r in disjoint_roots:
            members = " ".join(f"<{c}>" for c in sorted(tree[r]) + free)
            f.write(f"SubClassOf(<{PREFIX}together:{r}> ObjectIntersectionOf({members} owl:Thing))\n")
        f.write(")\n")
    print(f"{len(classes)} classes, {len(props)} object properties, {len(tree)} roots, "
          f"{len(disjoint_roots)} mutually disjoint roots, {len(free)} classes under roots outside the disjointness axiom")
    print("largest trees:", sorted(((len(v), k.rsplit('/', 1)[1]) for k, v in tree.items()), reverse=True)[:8])


def classification(path):
    """Returns (strict superclasses, equivalents) per class from a ROBOT output. ROBOT writes direct
    superclasses only (it removes redundant subclass axioms), so the superclasses are closed here."""
    text = open(path, encoding="utf-8").read()
    direct = collections.defaultdict(set)
    for a, b in re.findall(r"^SubClassOf\(<([^>]+)> <([^>]+)>\)$", text, re.M):
        if a != b:
            direct[a].add(b)
    equivalents = collections.defaultdict(set)
    for line in re.findall(r"^EquivalentClasses\((.*)\)$", text, re.M):
        if "owl:Nothing" in line:
            raise SystemExit(f"{path}: unsatisfiable classes: {line[:300]}")
        members = re.findall(r"<([^>]+)>", line)
        for m in members:
            equivalents[m].update(x for x in members if x != m)
    for a in list(equivalents):
        for b in equivalents[a]:
            direct[a] |= direct.get(b, set())
    supers = {}

    def close(c):
        if c not in supers:
            supers[c] = set()
            for p in direct.get(c, ()):
                supers[c] |= {p} | equivalents.get(p, set()) | close(p)
            supers[c] -= {c} | equivalents.get(c, set())
        return supers[c]

    declared = re.findall(r"^Declaration\(Class\(<([^>]+)>\)\)", text, re.M)
    for c in declared:
        close(c)
    return supers, equivalents, set(declared)


def most_specific(helper, supers, equivalents):
    """The named DU classes that subsume the helper class and have no other such class strictly below
    them: what HermiT's getObjectPropertyDomains/Ranges(p, direct=true) returns."""
    candidates = {c for c in supers[helper] | equivalents.get(helper, set()) if not c.startswith(PREFIX)}
    return sorted(c for c in candidates if not any(c in supers[d] for d in candidates))


def unsatisfiable(log, kind):
    """The properties whose KIND helper class ROBOT reports as unsatisfiable. ROBOT stops with
    'There are N unsatisfiable classes in the ontology.' and one 'unsatisfiable: IRI' line per class;
    when every class is satisfiable it says neither."""
    text = open(log, encoding="utf-8", errors="replace").read()
    listed = re.findall(r"unsatisfiable: (\S+)", text)
    announced = re.search(r"There are (\d+) unsatisfiable classes", text)
    if (int(announced.group(1)) if announced else 0) != len(listed):
        raise SystemExit(f"{log}: announces {announced and announced.group(1)} unsatisfiable classes, lists {len(listed)}")
    if not announced and not os.path.exists(log[:-4] + ".ofn"):
        raise SystemExit(f"{log}: no unsatisfiable classes and no output either; did the run finish?")
    helper = PREFIX + kind + ":"
    foreign = [x for x in listed if not x.startswith(helper)]
    if foreign:
        raise SystemExit(f"{log}: unsatisfiable classes that are not {kind} helpers, e.g. {foreign[0]}")
    return {x[len(helper):] for x in listed}


CHARACTERISTIC_AXIOMS = (
    ("functional", "FunctionalObjectProperty"),
    ("inverse-functional", "InverseFunctionalObjectProperty"),
    ("irreflexive", "IrreflexiveObjectProperty"),
    ("asymmetric", "AsymmetricObjectProperty"),
    ("transitive", "TransitiveObjectProperty"),
)


def results(ofn, rundir, outdir):
    classes, props, sub, disjoint = parse(ofn)
    asserted = set(open(ofn, encoding="utf-8").read().splitlines())
    counts = collections.Counter()
    with open(f"{outdir}/DU-inferred-properties.ofn", "w") as f:
        f.write("Prefix(owl:=<http://www.w3.org/2002/07/owl#>)\nOntology(\n")
        for kind, axiom in (("domain", "ObjectPropertyDomain"), ("range", "ObjectPropertyRange")):
            path = f"{rundir}/{kind}.ofn"
            supers, equivalents, declared = classification(path)
            for p in props:
                helper = f"{PREFIX}{kind}-of:{p}"
                if helper not in declared:
                    raise SystemExit(f"{path} says nothing about {helper}")
                found = most_specific(helper, supers, equivalents)
                for c in found:
                    line = f"{axiom}(<{p}> <{c}>)"
                    f.write(line + "\n")
                    counts[f"{axiom}, {'already asserted' if line in asserted else 'NEW'}"] += 1
                counts[f"{axiom}: properties with {len(found)} inferred value(s)"] += 1

        # A property has a characteristic exactly when its counterexample class is unsatisfiable.
        # Transitivity is left out when no two links of the property can follow each other (the chain
        # class is unsatisfiable): the axiom holds, but only vacuously, and the OWL API generator
        # behind ROBOT's ObjectPropertyCharacteristic leaves those out too.
        chainless = unsatisfiable(f"{rundir}/chain.log", "chain")
        for kind, axiom in CHARACTERISTIC_AXIOMS:
            has = unsatisfiable(f"{rundir}/{kind}.log", kind)
            if kind == "transitive":
                counts["TransitiveObjectProperty left out: only vacuously transitive"] = len(has & chainless)
                has -= chainless
            for p in props:
                if p in has:
                    line = f"{axiom}(<{p}>)"
                    f.write(line + "\n")
                    counts[f"{axiom}, {'already asserted' if line in asserted else 'NEW'}"] += 1
            if not has:
                counts[f"{axiom}: none"] = 0
        f.write(")\n")

    # Disjointness. together:R is satisfiable for every disjoint root R (ROBOT stops on an unsatisfiable
    # class and classification() refuses an output that has one), so the classes of one tree, and the
    # classes of the trees outside the disjointness axiom, can all share an instance: no two of them are
    # disjoint. Every other pair lies under two different roots of the DisjointClasses axiom and is
    # disjoint by inheritance.
    supers, equivalents, declared = classification(f"{rundir}/together.ofn")
    roots = forest(classes, sub)
    disjoint_roots = disjoint[0]
    missing = [r for r in disjoint_roots if PREFIX + "together:" + r not in declared]
    if missing:
        raise SystemExit(f"together.ofn does not classify {len(missing)} together: classes, e.g. {missing[0]}")
    root_of = {c: next(iter(roots[c])) for c in classes}
    in_disjoint = set(disjoint_roots)
    # These two files are large, so class IRIs are abbreviated when they share a namespace.
    namespace = os.path.commonprefix(classes)
    namespace = namespace[:max(namespace.rfind("/"), namespace.rfind("#")) + 1]
    if namespace and all(re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", c[len(namespace):]) for c in classes):
        prefix, name = f"Prefix(:=<{namespace}>)\n", lambda c: ":" + c[len(namespace):]
    else:
        prefix, name = "", lambda c: f"<{c}>"
    ordered = sorted(c for c in classes if root_of[c] in in_disjoint)
    header = prefix + "Ontology(\n" + "".join(f"Declaration(Class({name(c)}))\n" for c in ordered)
    pairs = 0
    with gzip.open(f"{outdir}/DU-inferred-disjoint-pairs.ofn.gz", "wt") as f:
        f.write(header)
        for i, a in enumerate(ordered):
            for b in ordered[i + 1:]:
                if root_of[a] != root_of[b]:
                    f.write(f"DisjointClasses({name(a)} {name(b)})\n")
                    pairs += 1
        f.write(")\n")
    with open(f"{outdir}/DU-inferred-disjoint.ofn", "w") as f:
        f.write(header)
        for c in ordered:
            r = root_of[c]
            if c != r:
                others = " ".join(name(x) for x in disjoint_roots if x != r)
                f.write(f"DisjointClasses({name(c)} {others})\n")
                counts["DisjointClasses axioms in DU-inferred-disjoint.ofn (one per non-root class)"] += 1
        f.write(")\n")
    counts["disjoint pairs of classes"] = pairs
    counts["disjoint pairs already asserted (pairs of roots)"] = len(disjoint_roots) * (len(disjoint_roots) - 1) // 2
    counts["classes disjoint with no other class"] = sum(1 for c in classes if root_of[c] not in in_disjoint)
    for k in sorted(counts):
        print(f"{counts[k]:>9}  {k}")


if __name__ == "__main__":
    if len(sys.argv) == 4 and sys.argv[1] == "generate":
        generate(sys.argv[2], sys.argv[3])
    elif len(sys.argv) == 5 and sys.argv[1] == "results":
        results(*sys.argv[2:])
    else:
        raise SystemExit(__doc__)
