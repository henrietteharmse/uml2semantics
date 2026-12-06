# Context: writer

Mapping the cached UML model to semantic-web artifacts. `UML2OWLWriter` produces an OWL 2 ontology in RDF/XML via the OWL API; `UML2SHACLWriter` produces a SHACL shapes graph in Turtle via Jena. Writers receive snapshots (`Set[UMLClass]`, `Set[UMLAttribute]`, `Set[UMLEnumeration]`) taken from the caches by `translate`, which runs the writer of each file `-g` selects. Neither writer depends on the other, and one file failing to be written does not stop the other.

## Glossary — the UML→OWL mapping

- **Class translation** — a UML class becomes a declared `owl:Class`, annotated with `rdfs:label` (the class label, falling back to the IRI string when the label is empty) and `rdfs:comment` for its definition.
- **Attribute translation** — depends on the attribute type:
  - *supported data type* → an `owl:DatatypeProperty` with the owning class as domain and the datatype as range;
  - *class or curie type* → an `owl:ObjectProperty` with the owning class as domain and the type class as range;
  - *untyped* → nothing. Nothing in the diagram says whether the attribute is an object property or a data property, so no property is written, and with it go the domain and the multiplicity restriction on the class. The model has already reported it as `BlankAttributeType`;
  - *enumeration type* → an `owl:ObjectProperty` with the owning class as domain and the enumeration's class as range.
  Properties get the same label/definition annotations as classes.
- **Enumeration translation** — a UML enumeration becomes a declared `owl:Class`, labelled and commented like a class and made equivalent to the `ObjectOneOf` of its values. Each *enumeration value* becomes a declared `owl:NamedIndividual` with a class assertion to that class, a label, and its definition as `rdfs:comment`. The values are declared pairwise different in one `DifferentIndividuals` axiom, since OWL makes no unique name assumption. The class assertion is entailed by the equivalence but is stated, so it is visible without a reasoner.
  - *no values* → the class only. An empty one-of is not valid OWL 2 and would assert that the class is empty, which a model still being drafted does not mean.
  - *one value* → the equivalence, but no `DifferentIndividuals`, which needs at least two.
  - *individuals rather than literals* — the alternative, a datatype defined as a one-of of strings, could not carry a curie, a label or a definition.
  - *`--no-enumeration-values`* → the class only, for every enumeration, exactly as for one with no values: no individuals, no one-of, no `DifferentIndividuals`. Everything that hangs off the class is unchanged: an attribute typed by the enumeration still ranges over it, and it is still a root of the default disjointness assumption, including the exception for enumerations that share a value, since they share it whether or not it is written. The switch exists because every one-of adds nominals, and a reasoner carries all of them through each of its tests: on a model with 202 enumerations and 1,619 values HermiT needed 25 minutes to classify. The model is untouched, so a writer that wants the values, such as the SHACL one, still has them.
- **Multiplicity translation** — a subclass-of-restriction axiom on the domain class:
  - `[n,n]`, n ≠ 0 → exact cardinality n;
  - `[m,n]`, m > 0 → intersection of min m and max n;
  - `[0,n]` → max n only;
  - `[n,*]`, n > 0 → min n only;
  - `[0,*]` and `[*,*]` → no restriction;
  - `[*,n]` → unreachable. The model rejects an unbounded min and substitutes `[0,*]`, so the writer only ever sees usable multiplicities; the branch survives because the compiler cannot prove that. It reports rather than ignoring: an impossible state that silently weakened the output would be invisible, which is the failure mode the diagnostics exist to prevent. Validating in the model rather than here is deliberate — the model is where the modeller's own input is, so the diagnostic can name the file and row.
  Object properties restrict over `owl:Thing`; data properties restrict over the range datatype.
- **Generalization set translation** — every child gets a `SubClassOf(child, parent)` axiom, plus per constraint combination:
  - *complete disjoint* → `DisjointUnion(parent, children)`;
  - *complete overlapping* → `EquivalentClasses(parent, UnionOf(children))`;
  - *incomplete disjoint* → `DisjointClasses(children)`;
  - *incomplete overlapping* → subclass axioms only.
  - *one child* — a disjoint union and a union each need two classes, so a **complete** set with one child, disjoint or overlapping, becomes `EquivalentClasses(parent, child)`: every instance of the parent is an instance of that child. It is reported as `CompleteGeneralizationSetWithOneChild`, once per run, by the translation and not by a writer. An **incomplete** set with one child writes its subclass axiom only.
- **Default disjointness assumption** — **classes with no parents and no shared descendants, together with enumerations that share no value, are declared mutually disjoint**, in one global `DisjointClasses` axiom. This is a deliberate modeling decision: UML classes are taken to denote disjoint sets unless the hierarchy says otherwise. `--no-owl-global-disjointness` leaves the axiom out of the ontology, for models that never intended the assumption. Which classifiers it covers is worked out by `DefaultDisjointness`, once per run and not by a writer, because the shapes graph states the same assumption about the same classifiers (see the UML→SHACL mapping), and a classifier that was left out is reported once, by the translation.
  - *No parents* — a class with a parent is left out. Disjointness within a hierarchy is the generalization set's business, and a class is never disjoint from its own superclass. Having *children* does not exclude a class: that says nothing about how it relates to classes outside its own hierarchy.
  - *No shared descendants* — two classes declared disjoint cannot have a common subclass, or that subclass is unsatisfiable, and two roots can share one. Where a class has more than one root among its ancestors, all of those roots are dropped, reported as `GlobalDisjointnessRelaxed`. Descendants rather than children, because a root can contradict another through a grandchild. All of them rather than the one that would suffice, because which to keep would be arbitrary. Deep single inheritance is untouched — a chain has exactly one root, and one class cannot contradict itself.
  - *Enumerations* — the class of every enumeration is a root: an enumeration has no parents, a value is never an instance of a UML class, and a value belongs to one enumeration. The exception is two enumerations given the same curie for a value. They share that individual, so declaring them disjoint would make the ontology inconsistent; all enumerations sharing a value are dropped from the axiom, reported as `GlobalDisjointnessRelaxed`. Name-only values cannot collide, being qualified by their enumeration. Because the one axiom spans classes and enumerations, it is written after both have been translated.
- **Error accumulation** — failed axiom additions are recorded instead of aborting, so a dropped axiom still leaves the rest of the ontology written. `generateOWL` returns `Seq[Diagnostic]`: a failed axiom becomes an `AxiomAdditionFailed` error, and a failure to write the file becomes `OntologySaveFailed`. See the reader context for what a diagnostic is.
- **Output serialization** — RDF/XML (`RDFXMLDocumentFormat`), written to `<name>.owl` where `-o` gives the name, with the ontology IRI from `-i`.

## Glossary — the UML→SHACL mapping

The mapping is defined rule by rule in `docs/specs/shacl-shapes.md`, with the reasons for each choice under its decisions. The terms below are the ones the code and the tests use; the specification is the authority where the two differ.

- **Shapes graph** — what `UML2SHACLWriter` writes: SHACL Core in Turtle, to `<name>-shape.ttl`. It names itself with one triple, `<iri> a owl:Ontology`, and imports nothing.
- **Shapes prefix** — the namespace every shape is named in, kept apart from the ontology prefix so that a shape does not take the IRI of a class. Given with `-s`, or made from the ontology prefix by `shapesPrefixFor`. The IRI of the shapes graph is the IRI of this prefix without its last `#` or `/`. It is passed to the writer and not cached with the prefixes of the model, because it decides no IRI there.
- **Class shape** — the node shape of a class, named by the name of the class, or by what follows the prefix of its curie when it has a curie only, with `Shape` added. It carries the label and definition of the class, and one **property shape**, a blank node, for each attribute of the class.
- **Targets carry the hierarchy** — a class shape has one `sh:targetClass` for the class and one for every descendant, so an instance of a child is validated against the shape of each ancestor without the data graph saying anything about the hierarchy. `sh:class` on a value is different: it reads `rdfs:subClassOf` from the graph that is validated, which is why data is meant to be validated together with the ontology.
- **Attribute type** — *supported data type* → `sh:datatype`; *`rdfs:Literal`* → `sh:nodeKind sh:Literal`; *class or curie type* → `sh:class`; *enumeration type* → `sh:in` over the IRIs of its values; *untyped* → no property shape, as the ontology has no property.
- **Multiplicity** — a min above zero becomes `sh:minCount`, a max that is a number `sh:maxCount`.
- **Enumeration shape** — the node shape of an enumeration: it targets the enumeration's class and has `sh:in` over its values. `--no-enumeration-values` is not consulted, since the switch is about reasoning speed.
- **Generalization set** — written on the shape of the parent: *complete disjoint* → `sh:xone`; *complete overlapping* → `sh:or`; *incomplete disjoint* → `sh:not` for each pair of children; *incomplete overlapping* → nothing. A *complete* set with one child becomes `sh:class` with that child, the counterpart of `EquivalentClasses` in the ontology.
- **Default disjointness shape** — the default disjointness assumption as one node shape without an IRI, which targets every classifier `DefaultDisjointness` covers and asks a focus node to be an instance of exactly one of them. `--no-shacl-global-disjointness` leaves it out.
- **Shape IRI conflict** — a shape that would take the IRI of a class or an enumeration, or two shapes that would take one IRI, are not written, and reported as `ShapeIRIConflict`. Everything else is written.
- **Error accumulation** — `generateSHACL` returns `Seq[Diagnostic]` as `generateOWL` does. A failure to write the file becomes `ShapesGraphSaveFailed`.

## Invariants and assumptions

- The writer is a pure consumer: it never mutates the model caches, and all identity/IRI decisions were made in the model context — the writer just calls `getIRI`/`getLabel`.
- Expected outputs for manual testing live in `src/test/resources/`; `runTest.sh` exercises an XMI-to-OWL translation end to end.
- Disjoint-classes, disjoint-union and equivalent-to-union axioms require at least two classes. A disjoint-classes axiom over fewer is skipped. A complete generalization set with one child is written as an equivalence instead (see *generalization set translation*).
- What a writer is told about default disjointness is decided before it runs: it is handed the classifiers to state the assumption about, an empty set when its switch leaves the assumption out.
- The two writers agree. Where the ontology says something of a diagram, the shapes graph asks for the same of the data, and where one leaves something out, as for an untyped attribute, so does the other.
