# SHACL specification: shapes for a UML class diagram

**Status: implemented.** All five layers of the [implementation order](#implementation-order)
are implemented, and with them every rule: the command line, a node shape for every class with a
property shape for each of its attributes (rules 1 to 20), enumerations (rules 21 to 25), the
hierarchy, the generalization sets and default disjointness (rules 26 to 32), and the expected
shapes graphs of the scenarios with the documentation. Every one of the
[decisions](#decisions) was confirmed on the date it names, between 2026-12-03 and 2026-12-06.
Nothing is [still open](#still-open).

This document specifies what a second writer produces from the same model as the ontology: a
[SHACL](https://www.w3.org/TR/shacl/) shapes graph.

The ontology says what the classes of a diagram *mean*. The shapes graph says what data about
them must *look like*, so that a data graph can be checked against the diagram: every attribute
within its multiplicity, every value of the type the diagram gives it, every value of an
enumeration one of its values.

Nothing about reading changes. The readers, the model and the caches are untouched, so every rule
and diagnostic of the reading specifications still applies. Only SHACL Core is used, and of that
only what a UML class diagram, as this tool reads it, can say; see [Scope](#scope).

Terms used here (*name*, *curie*, *identity*, *label*, *multiplicity*, *generalization set*,
*default disjointness assumption*, *diagnostic*) are the ones defined in the model, reader and
writer `CONTEXT.md` files. Terms of SHACL (*shapes graph*, *data graph*, *node shape*, *property
shape*, *focus node*, *value node*, *SHACL instance*) are used as the SHACL specification defines
them. Section numbers such as §4.1.1 are sections of that specification.

Prefixes in the examples: `sh:` is `http://www.w3.org/ns/shacl#`, and `rdf:`, `rdfs:` and `xsd:`
are the usual ones.

## Command line

| Flag | Meaning |
|------|---------|
| `-o`, `--output` | The name of the files to write, without an extension. Required. |
| `-g`, `--generate` | What to write: a comma-separated list of `owl` and `shacl`. Defaults to both. |
| `-s`, `--shapesPrefix` | The prefix of the shapes graph, as `name:iri`. Defaults to one made from the ontology prefix. |
| `--no-owl-global-disjointness` | Leaves the default disjointness assumption out of the ontology. It was `--no-global-disjointness`. |
| `--no-shacl-global-disjointness` | Leaves the default disjointness assumption out of the shapes graph. |

- **The name.** `-o` no longer names the ontology file. It gives one name, and the tool makes the
  name of each file from it: `.owl` is added for the ontology and `-shape.ttl` for the shapes
  graph. The name may include a directory. Nothing is removed from it, so a dot in the name
  stays.

  | `-o` | Ontology file | Shapes file |
  |------|---------------|-------------|
  | `employer` | `employer.owl` | `employer-shape.ttl` |
  | `out/employer` | `out/employer.owl` | `out/employer-shape.ttl` |
  | `employer.v2` | `employer.v2.owl` | `employer.v2-shape.ttl` |
  | `employer.owl` | `employer.owl.owl` | `employer.owl-shape.ttl` |

  The last row is what a command line written for an earlier version gives, where `-o` named
  the ontology file. The files are written as the table says, and the run reports it as the
  warning `OutputNameHasExtension`, which names the files that were written and the name to give
  instead. It is reported for a name that ends in `.owl`, `.rdf` or `.ttl`, in any case: the
  extensions of the files the tool writes or was given before. Any other ending, such as `.v2`,
  is taken to be part of the name.

  The long form `--ontology` is gone, and a command line that uses it is rejected when the
  arguments are parsed.

  A name that is empty, or that ends in a directory separator, is rejected when the arguments are
  parsed, because it names a directory and no file.

  The ontology is written as RDF/XML, as before. The extension never chose the format.
- **Default.** Without `-g` the tool writes both files. `-g owl` writes the ontology only, and
  `-g shacl` writes the shapes graph only. `-o` is required in each case.
- **Values.** They are read case-insensitively and in any order. A value that is not listed is
  rejected when the arguments are parsed, as an invalid `--overrides` value is. `shex` is the
  value a later ShEx writer would add. It is not accepted yet.
- **`-i`** names the ontology. The shapes graph takes its IRI from the shapes prefix (rule 1),
  so `-i` has no effect on it.
- **`-p` and `-x`** decide IRIs in the model, and so in both files.
- **`-s`** gives the shapes prefix: the namespace every shape is named in (rule 4), and with it
  the IRI of the shapes graph (rule 1). It is written as `-p` is, a name and an IRI with a colon
  between them. A value without a name or without an IRI is rejected when the arguments are
  parsed. It decides no IRI in the model, and it has no effect on the ontology.

  Without `-s` the shapes prefix is made from the ontology prefix. `-shape` is added to the name.
  `shapes` is added to the IRI as its last path segment, and the IRI ends as the ontology prefix
  ends, or in `/` when that ends in neither `#` nor `/`.

  | `-p` | Shapes prefix without `-s` | IRI of the shapes graph |
  |------|----------------------------|-------------------------|
  | `emp:http://example.com/employer#` | `emp-shape:http://example.com/employer/shapes#` | `http://example.com/employer/shapes` |
  | `emp:http://example.com/employer/` | `emp-shape:http://example.com/employer/shapes/` | `http://example.com/employer/shapes` |
  | `emp:http://example.com/employer` | `emp-shape:http://example.com/employer/shapes/` | `http://example.com/employer/shapes` |

  The shapes prefix may be the ontology prefix. The shapes are then named beside the classes, as
  the examples of the SHACL specification name them, and rule 8 applies.
- **`--no-enumeration-values`** has no effect on the shapes graph (rule 25).
- **Default disjointness** has one switch for each file, and neither switch touches the other
  file.

  `--no-owl-global-disjointness` leaves the disjointness axiom out of the ontology. It is the
  switch that was `--no-global-disjointness`, renamed because it no longer speaks for every file.
  The old name is gone, and a command line that uses it is rejected when the arguments are
  parsed.

  `--no-shacl-global-disjointness` leaves the shape of rule 32 out of the shapes graph.

  | Switches | Ontology | Shapes graph |
  |----------|----------|--------------|
  | Neither | Disjointness axiom | Shape of rule 32 |
  | `--no-owl-global-disjointness` | Nothing | Shape of rule 32 |
  | `--no-shacl-global-disjointness` | Disjointness axiom | Nothing |
  | Both | Nothing | Nothing |

  A model that never meant the assumption needs both switches when both files are written. With
  one of them the two files disagree: the second row checks data for what the ontology does not
  say, and the third lets data conform that the ontology says cannot exist. The third is for a
  diagram that means the assumption, checked against data that may type a node by two unrelated
  classes.

  A switch for a file that is not written changes nothing and is not reported, as
  `--no-shacl-global-disjointness` with `-g owl`.

`TranslationResult` gains the shapes file beside the ontology file, each present when it was
written.

## Scope

What of SHACL the translation uses, and for what:

| SHACL | Section | Used for |
|-------|---------|----------|
| `sh:NodeShape`, `sh:targetClass` | §2.1.3.2 | A class and its descendants, an enumeration |
| `sh:property`, `sh:path` | §2.3 | An attribute |
| `sh:name`, `sh:description` | §2.3.2.1 | The label and the definition of an attribute |
| `sh:datatype` | §4.1.2 | An attribute typed by a supported datatype |
| `sh:nodeKind` | §4.1.3 | An attribute typed `rdfs:Literal` |
| `sh:class` | §4.1.1 | An attribute typed by a class; the children of a generalization set |
| `sh:minCount`, `sh:maxCount` | §4.2.1, §4.2.2 | A multiplicity |
| `sh:in` | §4.8.3 | An enumeration |
| `sh:or`, `sh:xone`, `sh:not` | §4.6.3, §4.6.4, §4.6.1 | The constraints of a generalization set; default disjointness |

Everything else is out of scope, because the model has nothing to translate into it: string and
value-range constraints such as `sh:pattern` and `sh:minInclusive`, property pair constraints,
`sh:node`, qualified value shapes, `sh:closed`, property paths other than a single IRI, severities
other than the default, and all of SHACL-SPARQL.

## Rules

### The shapes graph

1. **One shapes graph, holding shapes and its own name.** It is written in Turtle. It declares
   no classes and no properties, and imports nothing, so a validator never has to fetch anything
   to use it. It names itself with one triple, `<iri> a owl:Ontology`. The IRI is the IRI of the
   shapes prefix without its last `#` or `/`: `http://example.com/employer/shapes` for
   `emp-shape:http://example.com/employer/shapes#`. Data can then point at the shapes graph with
   `sh:shapesGraph` (§3.3).
2. **Prefixes.** `sh`, `rdf`, `rdfs`, `xsd`, `owl`, every prefix configured with `-p` or `-x` and
   the shapes prefix are declared, so that the file reads as the diagram does. They carry no
   meaning. The shapes prefix is declared last, so it wins a clash of names.
3. **Order carries no meaning**, except that every `sh:in`, `sh:or` and `sh:xone` list is written
   in the order of the IRIs in it. SHACL does not care about the order. Sorting makes two runs
   over the same model write the same graph.

### Classes

4. **A class becomes a node shape that targets it.** The shape has the class as its
   `sh:targetClass`. Its IRI is the IRI of the shapes prefix, followed by the name of the class,
   followed by `Shape`: `emp-shape:PersonShape` for the class `Person`. A `/` is put before the
   name when the IRI of the shapes prefix ends in neither `#` nor `/`, as it is for the IRI of a
   class. The naming is the one the SHACL specification uses in its own examples, `ex:PersonShape`
   for `ex:Person`, moved to a namespace of its own. Rule 26 adds the descendants of the class as
   targets.

   A class given by a curie only has no name, and its shape is named by what follows the prefix
   of the curie: `Person` for `foaf:Person`. So the IRI of the class plays no part, and the shape
   of a class given by a curie is not named in the namespace of that curie:

   | Class | IRI of the class | IRI of the shape |
   |-------|------------------|------------------|
   | Name `Person` | `emp:Person` | `emp-shape:PersonShape` |
   | Name `Person` and curie `foaf:Person` | `foaf:Person` | `emp-shape:PersonShape` |
   | Name `Human` and curie `foaf:Person` | `foaf:Person` | `emp-shape:HumanShape` |
   | Curie `foaf:Person` only | `foaf:Person` | `emp-shape:PersonShape` |

   The label of the shape (rule 5) is still the label of the class, which for the last row is
   `foaf:Person`. Two classes can be named alike this way, and rule 8 says what happens then.
5. **Label and definition.** The shape carries the label of the class as `rdfs:label` and, when
   the class has one, its definition as `rdfs:comment`.
6. **Every class gets a shape**, including one without attributes and one built on the fly. A
   shape without attributes constrains nothing by itself. It is still where a generalization set
   of the class is written. An external class that only appears as the curie type of an attribute
   is not a class of the model and gets no shape.
7. **Shapes are open.** A focus node may have properties the diagram does not mention.
8. **A shape may not take the IRI of something in the model.** When the IRI of a shape is also
   the IRI of a class or an enumeration, the shape is not written and `ShapeIRIConflict` is
   reported. Writing it would turn that class into a shape of its own instances (§2.1.3.3). It
   takes a classifier in the namespace of the shapes for this to happen. With the shapes prefix
   made from the ontology prefix there is none. With `-s` set to the ontology prefix there is one
   for `Person` when the diagram also has a class `PersonShape`.

   Nor may two shapes take one IRI. Rule 4 gives the same IRI to the shapes of `foaf:Person` and
   `schema:Person` when both are given by a curie only, and to those of a class named `Person`
   and of `foaf:Person`. None of them is written, because which one to keep would be arbitrary,
   and `ShapeIRIConflict` is reported once for the IRI, naming the classifiers. Everything else is
   written as usual, and the classifiers still take part in the shapes of others, as targets and
   as types. The way out is to give one of them a name beside its curie: its shape is then named
   by that.

### Attributes

9. **An attribute becomes a property shape of the shape of its class.** It is a blank node, the
   value of `sh:property`, with the IRI of the attribute as its `sh:path`.
10. **Label and definition.** The property shape carries the label of the attribute as `sh:name`
    and, when the attribute has one, its definition as `sh:description`.
11. **Attributes of different classes do not meet.** Two classes may each have an attribute with
    the same curie, `dct:title` for one. Each gets its own property shape in its own node shape,
    with its own type and multiplicity.

### The type of an attribute

12. **A supported datatype** becomes `sh:datatype` with the IRI of the datatype.
13. **`rdfs:Literal`** becomes `sh:nodeKind sh:Literal`. No literal has the datatype
    `rdfs:Literal`, so `sh:datatype rdfs:Literal` would reject every value.
14. **A class of the diagram** becomes `sh:class` with the IRI of the class.
15. **A curie naming an external class** becomes `sh:class` with the IRI the curie expands to.
16. **No type** writes no property shape. The attribute is left out of the shapes graph, as it
    is left out of the ontology (decision 9), and its multiplicity is not checked. It was
    reported as `BlankAttributeType` when it was read.
17. **An enumeration** is rule 21.

### Multiplicity

18. **A min above zero** becomes `sh:minCount`. A min of zero writes nothing, since
    `sh:minCount 0` is always satisfied (§4.2.1).
19. **A max that is a number** becomes `sh:maxCount`. A max of `*` writes nothing.

    | Multiplicity | Written |
    |--------------|---------|
    | `[1,1]`, also when both cells are blank | `sh:minCount 1 ; sh:maxCount 1` |
    | `[2,2]` | `sh:minCount 2 ; sh:maxCount 2` |
    | `[1,5]` | `sh:minCount 1 ; sh:maxCount 5` |
    | `[0,3]` | `sh:maxCount 3` |
    | `[0,0]` | `sh:maxCount 0` |
    | `[2,*]` | `sh:minCount 2` |
    | `[0,*]`, `[*,*]` | nothing |

20. **An unusable multiplicity** reaches the writer as `[0,*]`, as it reaches the OWL writer, and
    so writes nothing. The model has already reported it.

### Enumerations

21. **An attribute typed by an enumeration** gets `sh:in` with the IRIs of the values of that
    enumeration. It gets no `sh:class`: a value is recognised by its IRI, so the data graph does
    not have to say again what the ontology says, that `Daily` is a `PaymentSchedule`.
22. **An enumeration becomes a node shape too**, named and labelled as the shape of a class is
    (rules 4, 5 and 8), with the enumeration as its `sh:targetClass` and the same `sh:in`. A node
    that claims to be a `PaymentSchedule` and is not one of its values is reported. This is what
    the one-of of the ontology says.
23. **The values are not described.** Their labels and definitions are in the ontology. The
    shapes graph only lists their IRIs.
24. **An enumeration without values** gets a node shape without `sh:in`, and an attribute typed by
    it gets `sh:class` with the IRI of the enumeration. An empty `sh:in` would reject every value,
    which a diagram still being drafted does not mean. This is the reasoning of the OWL writer
    for not writing an empty one-of.
25. **`--no-enumeration-values` is not consulted.** The switch exists because one-ofs make
    reasoning slow. A list of IRIs costs a validator nothing.

### Generalization

26. **The shape of a class also targets every descendant of the class.** It has one
    `sh:targetClass` for the class and one for each class of the model below it, at any depth.
    With `Employee` a child of `Person`, and `Manager` a child of `Employee`:

    ```turtle
    ex:PersonShape   sh:targetClass ex:Person , ex:Employee , ex:Manager .
    ex:EmployeeShape sh:targetClass ex:Employee , ex:Manager .
    ex:ManagerShape  sh:targetClass ex:Manager .
    ```

    A person is validated against the shape of `Person`. An employee is validated against the
    shape of `Employee` and the shape of `Person`, and a manager against all three. This holds
    whatever the data graph says about the hierarchy. SHACL by itself takes the hierarchy from
    the data graph (§1.1, §2.1.3.2): without these targets, a node typed `Employee` reaches the
    shape of `Person` only when the data graph also says that `Employee` is a subclass of
    `Person`.

    The targets of a shape are a set of nodes (§2.1.3), so a node that several targets select,
    as happens when the data graph does hold the hierarchy, is validated against the shape once.
    A class with several parents is a target of the shape of each of its ancestors. The shape of
    an enumeration (rule 22) is not affected, because an enumeration has no descendants.

    `sh:class` is not changed by this rule. See [Validating](#validating).
    A generalization set is written on the shape of its parent.

27. **Complete and disjoint** becomes `sh:xone` over one `[ sh:class Child ]` per child: an
    instance of the parent is an instance of exactly one child.
28. **Complete and overlapping** becomes `sh:or` over the same members: an instance of the parent
    is an instance of at least one child.
29. **Incomplete and disjoint** becomes, for every pair of children, `sh:not [ sh:class A , B ]`.
    A shape with two values for `sh:class` asks for an instance of both, so its negation says
    that no node is both.
30. **Incomplete and overlapping** writes nothing.
31. **A generalization set with one child.** Whether the set is disjoint says nothing when there
    is one child. Whether it is complete does: an instance of the parent is an instance of that
    child.

    | Set with one child | Shape of the parent | Ontology |
    |--------------------|---------------------|----------|
    | Complete, disjoint or overlapping | `sh:class Child` | `EquivalentClasses(Parent, Child)` |
    | Incomplete, disjoint or overlapping | Nothing | Nothing beyond the subclass axiom |

    `sh:class` stands directly on the node shape of the parent. It is what `sh:xone` and `sh:or`
    say over one member, without the list. A complete set with one child is reported as
    `CompleteGeneralizationSetWithOneChild`, because it makes the parent and the child the same
    class, and the tool cannot tell a set that is meant from one that is still being drafted.

### Default disjointness

32. **The default disjointness assumption becomes one node shape.** It is a blank node. Its
    `sh:targetClass` values are the classifiers the assumption covers, and it has one `sh:xone`
    over one `[ sh:class C ]` per classifier. A focus node is an instance of at least one of
    them, being a target, so exactly one means that no node is an instance of two. The
    classifiers are the ones the axiom of the ontology covers: classes with no parents and no
    shared descendants, and enumerations that share no value. They are the same whether or not
    the ontology is written, and whether or not it has its axiom. Fewer than two classifiers
    write nothing, and so does `--no-shacl-global-disjointness`. `--no-owl-global-disjointness`
    has no effect on the shape.

    A relaxation is reported as `GlobalDisjointnessRelaxed`, once per run, when at least one of
    the files written states the assumption. So `-g shacl` reports it as `-g owl` does. It is not
    reported with `-g shacl --no-shacl-global-disjointness`, or with both switches, because
    nothing written was relaxed.

    One shape is used because the size matters. Saying the same on the shape of each classifier
    would take a list of all the others on every one of them.

### Not translated

33. **Closed shapes.** A UML object has only the features of its classifiers, which suggests
    `sh:closed`. It is not written. A closed shape only knows its own property shapes, so the
    shape of `Person` would reject every attribute an `Employee` adds, and RDF data routinely
    carries properties, labels for one, that no diagram mentions.
34. **Datatype derivation.** `sh:datatype` compares datatypes by IRI. A value `"23"^^xsd:int`
    does not satisfy an attribute typed `xsd:integer`, although it does in the ontology (§4.1.2
    has exactly this example).

## What the simple employer example becomes

The classes and attributes of `scenarios/simple-employer/input/tsv`, with the `Renumeration` class
and the `PaymentSchedule` enumeration of [`tsv-enumerations.md`](tsv-enumerations.md) added, under
the ontology prefix `emp:http://uml2semantics.org/examples/employer#` and the shapes prefix made
from it. The attribute IRIs are
written against a base because they are not valid as prefixed names.

```turtle
@base        <http://uml2semantics.org/examples/employer> .
@prefix emp:       <http://uml2semantics.org/examples/employer#> .
@prefix emp-shape: <http://uml2semantics.org/examples/employer/shapes#> .
@prefix sh:        <http://www.w3.org/ns/shacl#> .
@prefix owl:       <http://www.w3.org/2002/07/owl#> .
@prefix rdfs:      <http://www.w3.org/2000/01/rdf-schema#> .
@prefix xsd:       <http://www.w3.org/2001/XMLSchema#> .

<http://uml2semantics.org/examples/employer/shapes> a owl:Ontology .

emp-shape:PersonShape a sh:NodeShape ;
  sh:targetClass emp:Person , emp:Employee , emp:Employer ;
  rdfs:label "Person" ;
  rdfs:comment "A human being." ;
  sh:property [ sh:path <#Person/name> ;
                sh:name "name" ;
                sh:description "The name of a person." ;
                sh:datatype xsd:string ;
                sh:minCount 1 ;
                sh:maxCount 1 ] ;
  sh:property [ sh:path <#Person/surname> ;
                sh:name "surname" ;
                sh:description "The surname of a person." ;
                sh:datatype xsd:string ;
                sh:minCount 1 ;
                sh:maxCount 1 ] ;
  sh:property [ sh:path <#Person/dateOfBirth> ;
                sh:name "dateOfBirth" ;
                sh:description "The date the person was born on." ;
                sh:datatype xsd:dateTime ;
                sh:minCount 1 ;
                sh:maxCount 1 ] .

emp-shape:EmployerShape a sh:NodeShape ;
  sh:targetClass emp:Employer ;
  rdfs:label "Employer" ;
  rdfs:comment "A person that employs people." ;
  sh:property [ sh:path <#Employer/employs> ;
                sh:name "employs" ;
                sh:description "An employer employs 1 or more employees." ;
                sh:class emp:Employee ;
                sh:minCount 1 ] .

emp-shape:EmployeeShape a sh:NodeShape ;
  sh:targetClass emp:Employee ;
  rdfs:label "Employee" ;
  rdfs:comment "A person that does work for an employer." ;
  sh:property [ sh:path <#Employee/employedBy> ;
                sh:name "employedBy" ;
                sh:description "An employee works for 1 employer." ;
                sh:class emp:Employer ;
                sh:minCount 1 ;
                sh:maxCount 1 ] ;
  sh:property [ sh:path <#Employee/renumeration> ;
                sh:name "renumeration" ;
                sh:class emp:Renumeration ;
                sh:minCount 1 ;
                sh:maxCount 1 ] .

emp-shape:RenumerationShape a sh:NodeShape ;
  sh:targetClass emp:Renumeration ;
  rdfs:label "Renumeration" ;
  sh:property [ sh:path <#Renumeration/paymentSchedule> ;
                sh:name "paymentSchedule" ;
                sh:in ( <#PaymentSchedule/Daily> <#PaymentSchedule/Monthly> <#PaymentSchedule/Weekly> ) ;
                sh:minCount 1 ;
                sh:maxCount 1 ] .

emp-shape:PaymentScheduleShape a sh:NodeShape ;
  sh:targetClass emp:PaymentSchedule ;
  rdfs:label "PaymentSchedule" ;
  rdfs:comment "The frequency at which an employee is paid." ;
  sh:in ( <#PaymentSchedule/Daily> <#PaymentSchedule/Monthly> <#PaymentSchedule/Weekly> ) .

[] a sh:NodeShape ;
  sh:targetClass emp:PaymentSchedule , emp:Person , emp:Renumeration ;
  sh:xone ( [ sh:class emp:PaymentSchedule ] [ sh:class emp:Person ] [ sh:class emp:Renumeration ] ) .
```

`Employer` and `Employee` are children of `Person`, so the shape of `Person` targets them too
(rule 26). Their generalization set is incomplete and overlapping, as every generalization set
read from TSV is, so rule 30 applies and the shape of `Person` has no constraint for it. The last
shape is rule 32. `Employer` and `Employee` have a parent and are not in it.

This graph was checked with the SHACL validator of Apache Jena 5.3.0, the version the build
already depends on, against a data graph with faults against a multiplicity, a class type, the
enumeration, the hierarchy and default disjointness. Each fault was reported and nothing else
was. The fault against the hierarchy, an `Employee` without a `name`, was reported with and
without the `rdfs:subClassOf` triples in the data graph, once each time.

## Validating

The shapes graph is meant to be used together with the ontology (decision 8). The data is
validated in one graph with the ontology the tool writes, ideally in a triple store that has the
ontology loaded as rules and infers from it. The graph that is validated then holds the
generalizations of the diagram as `rdfs:subClassOf` triples, and after inference a node typed
`Employee` is typed `Person` as well. Every `sh:class` the rules write follows the hierarchy.

Inference changes how one fault is reported. The ontology gives an attribute typed by a class
that class as its range, so a value of another class is inferred to be an instance of the class
of the attribute as well, and `sh:class` (rule 14) finds it in order. The fault is reported where
the diagram says the two classes are disjoint: by the shape of rule 32, or by the generalization
set of rule 27 or 29. Where they are not disjoint nothing is reported, and by the ontology
nothing is wrong.

This was checked with the SHACL validator and the RDFS reasoner of Apache Jena 5.3.0, on a
`Company` with `contact: Person [0,*]`, `Employee` as a child of `Person`, and two values of
`contact`, one typed `Employee` and one typed `Company`:

| What is validated | Results |
|-------------------|---------|
| The data alone | Both values, for `sh:class` |
| The data and the ontology, without inference | The value typed `Company`, for `sh:class` |
| The data and the ontology, with inference | The value typed `Company`, for the `sh:xone` of rule 32 |

Rule 26 does not depend on any of this. A node typed `Employee` is validated against the shape
of `Person` whether or not the graph says that `Employee` is a subclass of `Person`.

Data validated on its own, without the ontology, is not what the shapes graph is written for.
What happens then:

| Rule | What happens | Noticed? |
|------|--------------|----------|
| 14, an attribute typed `Person` whose value is typed `Employee` | The value is reported, although the diagram allows it | Yes, a result that should not be there |
| 27 and 28, a node typed by a grandchild only | The node is reported as an instance of no child | Yes, a result that should not be there |
| 29, a node typed by a descendant of each of two disjoint children | Nothing is reported | No |
| 32, a node typed by a descendant of each of two unrelated classes | Nothing is reported. The shape of rule 32 targets the classes at the top only, so the node is not even a focus node of it | No |

The ontology also types every value of an enumeration, which rule 22 then checks and finds in
order.

## Diagnostics

The writer returns its diagnostics as the OWL writer does. The four codes are new.
`GlobalDisjointnessRelaxed` is not a diagnostic of either writer. The classifiers default
disjointness covers are worked out once, for both files, and the translation reports what was
left out (rule 32). `OutputNameHasExtension` is not a diagnostic of either writer either. It is
about the command line, and the translation reports it once, whichever files are written.
`CompleteGeneralizationSetWithOneChild` is reported by the translation as well, once for both
files, because both translate the set.

| Situation | Severity | Code |
|-----------|----------|------|
| The IRI of a shape is the IRI of a class or an enumeration (rule 8) | Error | `ShapeIRIConflict` |
| The shapes of two or more classifiers would have the same IRI (rule 8) | Error, once for the IRI | `ShapeIRIConflict` |
| The shapes file could not be written | Error | `ShapesGraphSaveFailed` |
| The name given with `-o` ends in `.owl`, `.rdf` or `.ttl` | Warning | `OutputNameHasExtension` |
| A complete generalization set has one child (rule 31) | Warning, once for the set | `CompleteGeneralizationSetWithOneChild` |

A shapes file that could not be written does not stop the ontology from being written, and the
other way round.

## Test cases

The SHACL specification is the source of test cases wherever it has an example of what a rule
writes. A case of this kind has the usual TSV input, and two more files:

- **`<case>.shapes.ttl`**, the golden: the shapes graph the rules predict, written by hand in
  Turtle and compared with what the tool wrote as a graph, blank nodes matched by structure.
- **`<case>.data.ttl`**, a data graph. The suite validates it against what the tool wrote and
  asserts the exact set of results, each as focus node, path and constraint component.

A golden alone would show that the tool writes the graph that was predicted. The data graph shows
that the prediction means what the diagram means.

A case may have more than one data graph or golden, each with a name before the ending:
`<case>.data-with-hierarchy.ttl` beside `<case>.data.ttl`, and `<case>.left-out.shapes.ttl` for
what a switch makes of the shapes graph.

Cases live under `src/test/resources/cases/shacl/<group>/`. They are translated with the ontology
prefix `ex:http://example.com/ns#`, the namespace of the examples in the specification, and their
attributes are given curies such as `ex:ssn`, so that the paths are the ones the examples use.
Their shapes are named under the shapes prefix made from it,
`ex-shape:http://example.com/ns/shapes#`.

The cases taken from the specification are translated with `-s ex:http://example.com/ns#` as
well, so that their shapes have the IRIs the examples give them: `ex:PersonShape`.

An example is adapted in three ways, and only these:

- **Its focus nodes are typed.** Most examples choose their focus nodes with `sh:targetNode`. A
  diagram has no way to name a node, so the class of the case is added as the type of each.
- **What a diagram cannot say is left out**, and so are the results that depend on it.
- **An attribute is given a type where the example has none.** An attribute without a type gets
  no property shape (rule 16). The type is that of the values in the example, and adds no result.

| Example | What the case models | Expected results |
|---------|----------------------|------------------|
| §1.4, `ex:PersonShape` | `Person` with `ssn: xsd:string [0,1]` and `worksFor: Company [0,*]` | `ex:Bob` for `sh:maxCount` on `ex:ssn`, `ex:Calvin` for `sh:class` on `ex:worksFor`. Not the two results that come from `sh:pattern` and `sh:closed`. |
| §4.1.1, `sh:class` | `Person` with `address: PostalAddress [0,*]` | `ex:Carol` |
| §4.1.2, `sh:datatype` | `Person` with `age: xsd:integer [0,*]` | `ex:Bob`, and `ex:Carol` whose value is an `xsd:int` (rule 34) |
| §4.2.1, `sh:minCount` | `Person` with `name: xsd:string [1,*]` | `ex:Bob` |
| §4.2.2, `sh:maxCount` | `Person` with `birthDate: xsd:string [0,1]`, the value of the example being a plain string | None. The example conforms. |
| §4.8.3, `sh:in` | `Pony` with `color: Color [0,*]`, and the enumeration `Color` with the values `ex:Pink` and `ex:Purple` | None for `ex:RainbowPony`. A second pony with another colour is added, and is reported. |
| §2.1.3.2, second example | `Person` with a mandatory attribute, and its child `Doctor` | `ex:Who`, a `Doctor`, is checked as a `Person`. `ex:House` is not a target. A variant without the `rdfs:subClassOf` triple gives the same results (rule 26). |

Every row was run with that validator before this document was finished, on shapes written by
hand as the rules predict them, as were the patterns of rules 13, 22, 27 to 29 and 32. All gave
the results stated.

Fixtures taken from the specification name the section they come from and carry the notice the
W3C document licence asks for.

Rules with no example in the specification get cases of their own:

- **Multiplicity**, one case per row of the table under rule 19, mirroring the TSV multiplicity
  group.
- **`rdfs:Literal`** (rule 13), an attribute without a type (rule 16) and a curie type (rule 15).
- **An enumeration without values** (rule 24) and the shape of an enumeration (rule 22).
- **The four generalization set combinations** (rules 27 to 30). The examples of §4.6.3 and
  §4.6.4 choose between properties, not between classes. These cases read XMI, because TSV cannot
  state the constraints.
- **A generalization set with one child** (rule 31): complete and disjoint, complete and
  overlapping, and incomplete. Each has a data graph with an instance of the parent that is not
  an instance of the child. The group `xmi/generalization` has the same three diagrams with the
  ontology each gives, and checks that the warning is given once when both files are written.
- **Default disjointness** (rule 32): each row of the table of switches under
  [Command line](#command-line), checking both files, so that each switch is seen to leave the
  other file alone. `GlobalDisjointnessRelaxed` with `-g shacl`, with and without
  `--no-shacl-global-disjointness`, and once only when both files state the assumption.
- **The shapes prefix** (rules 1, 2 and 4): the one made from each ending of an ontology prefix,
  one given with `-s`, a value of `-s` that is rejected, the triple that names the shapes graph,
  and the shape of a class and of an enumeration given by a name and a curie, and by a curie
  only.
- **`ShapeIRIConflict`** (rule 8), with `-s` set to the ontology prefix, and the same diagram
  without `-s`, where both shapes are written. And two classes whose shapes would have one IRI,
  a class by its name and another by its curie.
- **The command line**: no `-g`, each value of `-g`, an invalid value, the names of both files
  for each row of the table under [Command line](#command-line), a name that is rejected, the
  long forms `--output` and `--ontology`, and the earlier name `--no-global-disjointness`. For
  `OutputNameHasExtension`: a name that ends in each of the three extensions and in another
  case, a name that ends in any other extension, and what the warning names with `-g owl`.

Each scenario also has an expected shapes graph beside each expected ontology, `<name>-shape.ttl`
beside `<name>.owl`, captured and reviewed as the expected ontologies are.

## Implementation order

One layer at a time, each with its cases:

1. The command line: `-o`, `-g`, the names of the two files, the result, and a writer that writes
   an empty shapes graph.

   This layer was implemented before decisions 6 and 7, and brought in line with them in a step
   of its own: `-o`, `--output` as a name, the two file names made from it, and both files by
   default. That step also changed whatever passed `-o`: the helpers of the test suites, the
   examples in `README.md`, `runTest.sh` and `examples/dcat2`. The blog post describes version
   0.0.3 and stays as it is.
2. Classes, attributes, attribute types and multiplicity (rules 1 to 20), with the cases taken
   from the SHACL specification.

   Implemented, with the cases under `cases/shacl` in the groups `specification`, `class`,
   `attribute`, `attribute-type` and `multiplicity`. The examples of §1.4, §4.1.1, §4.1.2, §4.2.1
   and §4.2.2 are the ones this layer can model. Those of §4.8.3 and §2.1.3.2 belong to layers 3
   and 4.
3. Enumerations (rules 21 to 25).

   Implemented, with the example of §4.8.3 in the group `specification` and the other cases in
   the group `enumeration`.
4. Generalization sets and default disjointness (rules 26 to 32).

   Implemented, with the example of §2.1.3.2 in the group `specification` and the other cases in
   the groups `generalization` and `disjointness`. The cases of the earlier layers with two
   classifiers that default disjointness covers gained the shape of rule 32 in their goldens.
   `--no-shacl-global-disjointness` came with this layer. The choice of the classifiers moved out
   of the OWL writer, so that both writers are given the same ones.
5. Expected shapes graphs for the scenarios, and the documentation: `README.md`, `CLAUDE.md`, the
   writer and test `CONTEXT.md` files, and the changelog.

   Implemented. Each expected ontology of a scenario has its expected shapes graph beside it,
   `<name>-shape.ttl`, written by the tool and reviewed against the rules, and `ScenarioSuite`
   checks both in one run. The reader `CONTEXT.md` and `CONTEXT-MAP.md` changed as well. The
   changelog lists everything under `[Unreleased]`, including the entry for an attribute without
   a type, which stood under a version that was released without it.

## Decisions

Proposed on 2026-11-28 with this document. Each decision names the date on which it was
confirmed.

1. **A shape of its own, not the class as a shape.** Decided on 2026-12-06, as proposed. SHACL
   also lets a class be its own shape (§2.1.3.3), which needs no second IRI. It was not chosen
   because it says of an IRI that may be someone else's, `schema:Person` for one, that it is a
   shape, and because the class would carry its constraints beside its axioms wherever the
   shapes graph and the ontology are loaded together. Decision 10 builds on this one: the shapes
   prefix exists because shapes have IRIs of their own. The price is rule 8.
2. **Property shapes are blank nodes.** Decided on 2026-12-06, as proposed. That is how every
   example of the specification writes them. An IRI for each would let others refer to a
   property shape or deactivate it (§2.1.6), and would need one more rule for minting IRIs and
   more names that can clash under rule 8. IRIs can be added later without breaking anyone,
   while taking them away again would break whoever refers to them.
3. **`sh:in` on the attribute, not a reference to the shape of the enumeration.** Decided on
   2026-12-06, as proposed. `sh:node` pointing at the shape of rule 22 would write each list
   once. The list is repeated instead because a result then names `sh:in` and the offending
   value, and because tools that build forms read the choices from the property shape. The
   lists cannot drift apart, since both are written from the same enumeration.
4. **The shapes carry the hierarchy as targets** (rule 26). Decided on 2026-12-03: an employee
   is validated against the shape of `Employee` and the shape of `Person` without help from the
   data graph. The first proposal left the hierarchy to the data graph, as SHACL intends, and a
   node typed `Employee` alone then escaped the shape of `Person` without any report.

   `sh:node` from the shape of the child to the shape of the parent was the other way to write it,
   and reads more like a generalization. It was not chosen because of what it reports. A missing
   `name` is reported as a failure of `sh:node` on the node, without the path. A manager with a
   fault against the shape of `Person` and another against the shape of `Employee` gets one such
   result for both. And when the data graph does hold the hierarchy, a fault is reported both
   ways, with its path and as a failure of `sh:node`. The price of targets is that the hierarchy
   is written twice, in the ontology and here, and that the shape of a class high in a large
   hierarchy has a long list of targets.
5. **Default disjointness is written, as one shape, with a switch of its own** (rule 32).
   Decided on 2026-12-06. The question was whether it belongs in the shapes graph at all. No
   element of the diagram states it, and it reports any node typed by two unrelated classes of
   the diagram, which data gathered from several sources may well contain. It is written all the
   same, so that the two files of one diagram agree by default: data that conforms to the shapes
   does not contradict the ontology on this point.

   Each file has a switch of its own: `--no-owl-global-disjointness` for the ontology and
   `--no-shacl-global-disjointness` for the shapes graph. The first proposal had
   `--no-global-disjointness` as the only switch, for both files, so the assumption could not be
   kept in one and dropped from the other. That switch is now the one for the ontology, and it
   was renamed so that its name says which file it is for. The price is that every command line
   that uses the old name changes, that a model which never meant the assumption needs two
   switches, and that the two files disagree when only one is given.
6. **`-o` is a name, not a file.** Decided on 2026-12-03. The first proposal kept `-o` as the
   ontology file, extension included, and made the name of the shapes file from it by replacing
   the extension. Now neither file is named after the other. The postfix stays `-shape.ttl`. The
   letter `-o` was kept, with `--output` as its long form. The price is that every existing
   command line changes, and that one left unchanged is not rejected: it writes
   `employer.owl.owl`. Decision 11 has it reported.
7. **Both files by default.** Decided on 2026-12-03. The first proposal defaulted to `owl`, so
   that existing command lines wrote what they wrote. They change with decision 6 anyway.
8. **`sh:class` takes the hierarchy from the graph that is validated.** Decided on 2026-12-06:
   data is validated together with the ontology, ideally in a triple store that has the ontology
   loaded as rules and infers from it, so that a node typed `Employee` is a `Person` there as
   well. See [Validating](#validating).

   The other way to write it was, for a class with descendants,
   `sh:or ( [ sh:class ex:Employee ] [ sh:class ex:Manager ] [ sh:class ex:Person ] )` in place
   of `sh:class ex:Person`, and the descendants as further targets of the shape of rule 32. It
   was checked and accepts an `Employee` without the `rdfs:subClassOf` triples. It was not chosen
   because the ontology supplies them, and it would have cost a longer shapes graph, results
   that name `sh:or` and not the class that was expected, and a property shape that no longer
   states the type of its attribute as `sh:class`.

   Rule 26 stays. Used this way the targets it adds select nodes that the hierarchy selects
   already, and a node selected twice is validated once.
9. **An attribute without a type is left out of both files.** Decided on 2026-12-06. Nothing in
   the diagram says whether it is an object property or a data property, so the ontology writes
   no property for it, and with the property go its domain and the restriction its multiplicity
   puts on the class. Until now the ontology made it an object property with a domain and no
   range, which was a guess. The attribute is still read into the model and still reported as
   `BlankAttributeType`.

   The shapes graph leaves it out as well (rule 16). A property shape with the path and the
   multiplicity and no constraint on the values was the other way. It takes neither side, so the
   reason above does not apply to it, and it was what rule 16 said at first. It was not chosen
   because the two files would then not cover the same attributes: the shapes graph would name a
   property the ontology does not have. The price is that the multiplicity of such an attribute
   is not checked.

   Both were implemented on the same day, with the cases `tsv/attribute-type/blank-type` and
   `shacl/attribute-type/untyped`. The cases for §4.2.1 and §4.2.2 had attributes without a type
   and were given one. The decision came from the question whether rule 16 should exclude
   literals, to agree with the object property the ontology used to write.
10. **The shapes graph has a namespace and an IRI of its own.** Decided on 2026-12-06. Every
    shape is named under a shapes prefix (rule 4), and the shapes graph names itself with the IRI
    of that prefix (rule 1). The prefix is given with `-s`, and made from the ontology prefix when
    it is not.

    The first proposal named a shape by adding `Shape` to the IRI of its class, and gave the
    shapes graph no IRI. The shape of a class with the curie `foaf:Person` was then
    `foaf:PersonShape`, an IRI in a namespace the modeller does not own, which is what decision 1
    set out to avoid. Naming such a shape under the ontology prefix was considered. A namespace
    for all shapes was chosen because it is one rule for every classifier, because it keeps what
    the two files mint apart, so that rule 8 has nothing to report unless the modeller puts them
    together, and because it gives the shapes graph an IRI at no further cost.

    The shape of a classifier given by a curie only is named by what follows the prefix of the
    curie, so that `foaf:Person` gets `PersonShape`. Decided on the same day. The first
    implementation named it by the whole curie, `foaf:PersonShape` under the shapes prefix. That
    cannot clash, since no two classifiers have the same label, but it puts a curie inside a
    name. The price is the second half of rule 8: two classifiers can now ask for the same shape
    IRI, and get no shape until one of them is given a name.

    `-s` is optional so that a command line needs nothing more to get a shapes graph, which is
    written by default. The price is an IRI the modeller did not write, although it lies under
    the ontology prefix, which is theirs. A class named `shapes` under an ontology prefix that
    ends in `/` has the IRI this gives the shapes graph. `-s` is the way out.

    The triple that names the shapes graph types it as an `owl:Ontology`. A graph that holds both
    files therefore has two ontology headers, which OWL tools do not accept. Used as decision 8
    intends, the ontology sits with the data and the shapes graph apart from both.

    There is no `owl:imports` of the ontology. A validator that follows `owl:imports` adds what
    it finds to the *shapes* graph, and `sh:class` reads the hierarchy from the *data* graph.
    Under decision 8 the ontology sits with the data because it is loaded there, and an import
    from the shapes graph adds nothing to that. It would make validation depend on the ontology
    IRI resolving, which an IRI given with `-i` often does not.

    Implemented on the same day. Every golden changed with it. The cases of the group `class`
    for a curie, and those of the command line for `-s`, came with it.

11. **A name that ends in an extension is reported, not rejected and not changed.** Decided on
    2026-12-06. A command line written for an earlier version passes `-o employer.owl`, and under
    decision 6 it gets `employer.owl.owl` without a word. The run now gives the warning
    `OutputNameHasExtension` for a name that ends in `.owl`, `.rdf` or `.ttl`.

    Rejecting the name would turn every such command line into a failure, for a name the tool
    can write. Removing the extension would bring back what decision 6 took away, a name that
    the tool reads something into, and it would have to say which endings count: `employer.v2`
    ends in a dot and letters as well. The price of the warning is that it is also given to
    someone who wants that name.

    The warning does not depend on `-g`. It names the files that were written, so with `-g owl`
    only the ontology file. Implemented on the same day.
12. **A complete generalization set with one child makes the parent the child.** Decided on
    2026-12-06. The two files disagreed. The shapes graph wrote nothing for a set with fewer
    than two children. The ontology wrote a disjoint union of the one child for a complete and
    disjoint set, which OWL 2 does not allow, since a disjoint union needs two classes, and
    which a reasoner that accepts it reads as the parent being equivalent to the child. For a
    complete and overlapping set it wrote nothing.

    Now "complete" is honoured whatever the number of children, and only "disjoint" needs two.
    Exactly one of one child and at least one of one child both mean that child, so rules 27 and
    28 give `sh:class Child`, and the ontology declares the two classes equivalent, which is
    valid OWL 2. Under decision 8 a triple store that has the ontology infers the child for
    every instance of the parent, and such data conforms.

    Writing nothing in both files was the other choice. It would have dropped what the diagram
    says, which is right only if a complete set with one child is always a draft. The tool does
    not second-guess a complete set with two children either.

    The warning was not part of what was asked. It is given because the statement is a strong
    one to make without a word, as for an enumeration without values. The price is a warning on
    every run for a model that means it.

    Implemented on the same day, in both writers. The cases are in the groups
    `shacl/generalization` and `xmi/generalization`.

## Still open

Nothing. Every point that was listed here was decided: see decisions 8 to 12.
