`uml2semantics` is an application that allows you to translate a UML class diagram to an OWL 2 ontology. Translating a UML 
class diagram to an OWL 2 ontology allows one to reason over the ontology and thereby discover possible 
inconsistencies or unintended consequences. The UML to OWL translation we use is based on
[UML to OWL](https://henrietteharmse.com/uml-vs-owl/uml-class-diagram-to-owl-and-sroiq-reference/), which
provides the related Manchester syntax and SROIQ semantics.

From the same diagram `uml2semantics` also writes a [SHACL](https://www.w3.org/TR/shacl/) shapes graph, which data
about the classes of the diagram can be validated against. See [SHACL shapes graph](#shacl-shapes-graph).


# Project status
`uml2semantics` is in the very early stages of development and thus is missing many features. Currently it has support 
for specifying classes, attributes/associations and enumerations using TSV files or an XMI file, and for writing an
OWL 2 ontology and a SHACL shapes graph from them.


# Assumption
This tool assumes that the UML class diagrams are conceptual models and as such they contain no implementation related 
details like interfaces, access modifiers or operations.

# Downloading
Download `uml2semantics.jar` from the [latest release](https://github.com/henrietteharmse/uml2semantics/releases/latest).
Each release also carries a versioned copy of the jar and a `SHA256SUMS` file to check the download against:

```
sha256sum -c SHA256SUMS
```

# Java Version
Java 17 or newer. Apache Jena 5, which uml2semantics builds on, requires Java 17.

# Citing
Release metadata for citation lives in [CITATION.cff](CITATION.cff). Releases are archived on
[Zenodo](https://zenodo.org), which mints a DOI for each one; cite the DOI of the version you used.

# Command Line Parameters

| Short | Long | Required | Description |
|-------|------|----------|-------------|
| `-c` | `--classes` | No | TSV file containing UML class information |
| `-a` | `--attributes` | No | TSV file containing UML class attribute information |
| `-e` | `--enumerations` | No | TSV file containing UML enumerations |
| `-n` | `--enumeration-values` | No | TSV file containing the values of UML enumerations |
| `-m` | `--xmi` | No | An XMI file exported from a UML tool |
| `-o` | `--output` | **Yes** | Name of the files to write, without an extension. The OWL ontology is written to `<name>.owl` and the SHACL shapes graph to `<name>-shape.ttl`. |
| `-g` | `--generate` | No | What to write: `owl`, `shacl`, or both separated by a comma. Both by default. |
| `-i` | `--ontologyIRI` | **Yes** | IRI of the ontology (e.g., `https://example.com/ontology`) |
| `-p` | `--ontologyPrefix` | **Yes** | Prefix for the ontology (e.g., `ex:https://example.com/ontology/`) |
| `-s` | `--shapesPrefix` | No | Prefix the shapes of the SHACL shapes graph are named under (e.g., `ex-shape:https://example.com/ontology/shapes/`). By default it is made from the ontology prefix: `-shape` is added to its name and `shapes` to its IRI. |
| `-x` | `--prefixes` | No | Comma-separated list of additional prefixes (`name:uri,...`) |
|  | `--overrides` | No | When both XMI and TSV are provided: `TSV` (default) or `XMI`. Indicates which source takes precedence. |
|  | `--no-owl-global-disjointness` | No | Disables, in the ontology, making all classes that are not part of a generalization set mutually disjoint. Needed when a class has more than one parent. |
|  | `--no-shacl-global-disjointness` | No | Leaves the same assumption out of the SHACL shapes graph, where it is one shape that asks a node to be an instance of exactly one of those classes. |
|  | `--no-enumeration-values` | No | Leaves the values of enumerations out of the ontology. An enumeration is still translated to a class, but without its individuals and without being made equivalent to the one-of of them. The values are still read. Use it when a reasoner is too slow on a model with many enumerations. |

At minimum, you must provide either TSV files (`-c`, `-a`, `-e`, `-n`) or an XMI file (`-m`) as input, along with the three required options (`-o`, `-i`, `-p`).

`-o` takes a name and not a file: the tool adds `.owl` and `-shape.ttl` to it. Up to version 0.1.2 `-o` named the
ontology file, so `-o employer.owl` now writes `employer.owl.owl`. A name that ends in `.owl`, `.rdf` or `.ttl` is
reported with a warning that says which files were written.

# Quick Start
## Employer and Employee example 
As a quick start here is a small UML class diagram that we will translate to OWL. We define a `Person` class 
that has attributes `name`, `surname` and  `dateOfBirth`. The types we use are `name` and `surname` is `xsd:string` 
and for `dateOfBirth` we use `xsd:dateTime`. `Employee` and `Employer` extends `Person`. An employee has exactly 1 
employer and an employer has 1 or more employees. An employee also has exactly 1 `Renumeration`, which has a `rate` of
type `xsd:decimal` and a `paymentSchedule`. The type of `paymentSchedule` is the enumeration `PaymentSchedule`.

![Employer Example](./docs/SimpleEmployerWithEnumExample.png)

### TSV representation
UML class diagram information can be specified using TSV files. First create
the TSV file for your classes. It has the following format:


| Curie | Name         | Definition | Parents |
|-------|--------------|------------|---------|
|       | Person       |            |         |
|       | Employee     |            | Person  |
|       | Employer     |            | Person  |
|       | Renumeration |            |         |

Here we only specify the name for each class, hence the reason we used the **Name** column to define our classes. Since
`Employee` and `Employer` both extend the `Person` class, we add `Person` to **Parents** column. Multiple parents are
separated by `|`. Curie refer to compact URI based on the [W3C CURIE syntax](https://www.w3.org/TR/2010/NOTE-curie-20101216/).

To specify attributes we use the following format. 

| Class        | Curie | Name            | ClassEnumOrPrimitiveType | MinMultiplicity | MaxMultiplicity | Definition | 
|--------------|-------|-----------------|--------------------------|-----------------|-----------------|------------|
| Person       |       | name            | xsd:string               |                 |                 |            |
| Person       |       | surname         | xsd:string               |                 |                 |            |
| Person       |       | dateOfBirth     | xsd:dateTime             |                 |                 |            |
| Employee     |       | employedBy      | Employer                 | 1               | 1               |            |
| Employee     |       | renumeration    | Renumeration             | 1               | 1               |            |
| Employer     |       | employes        | Employee                 | 1               | *               |            |
| Renumeration |       | rate            | xsd:decimal              | 1               | 1               |            |
| Renumeration |       | paymentSchedule | PaymentSchedule          | 1               | 1               |            |

**Class** refers to the class for which we are defining the attributes. Attributes can also be defined using curies, 
but we again only used names for now. The type of an attribute can be a primitive, a class or an enumeration. Currenlty XML primitive data
types as used in [Protege Desktop](https://protege.stanford.edu/) data types are supported. When no multiplicity is given,
[1..1] is assumed. `*` is to refer to infinite as per usual.

#### Enumerations
An enumeration is specified using two more TSV files. The first lists the enumerations:

| Curie              | Name            | Definition                        |
|--------------------|-----------------|-----------------------------------|
| emp:SalarySchedule | PaymentSchedule | Defines the frequency of payments |

Here the enumeration is given both a name and a curie, which means it can be referred to by either.

The second lists the values of each enumeration, where **Enumeration** refers to the enumeration a value belongs to:

| Enumeration        | Curie       | Name   | Definition                                             |
|--------------------|-------------|--------|--------------------------------------------------------|
| emp:SalarySchedule | emp:Daily   |        | Employee gets paid at the end of each day              |
| PaymentSchedule    |             | Weekly | Employee gets paid at the end of each week on a Friday |
| emp:SalarySchedule | emp:Monthly |        | Employee gets paid at the last day of the month        |

All three rows add a value to the same enumeration, since `PaymentSchedule` and `emp:SalarySchedule` are its name and
its curie. A value, like a class, is specified using a name, a curie or both.

To use an enumeration as the type of an attribute, give its name or curie in the **ClassEnumOrPrimitiveType** column of
the attributes file, as the `paymentSchedule` attribute of `Renumeration` does above. An enumeration is translated to an
OWL class that is equivalent to the set of its values, each value being an individual. The full rules are in the
[TSV enumerations specification](./docs/specs/tsv-enumerations.md). Enumerations are passed using the `-e` and `-n`
options.

A Google spreadsheet for this UML class diagram can be found [here](https://docs.google.com/spreadsheets/d/1FXpbc52Ag24Htj3Qq36Z743QB5SzlShzjeg98uxd2Xo/edit?usp=sharing).
Save the Classes, Attributes, Enumerations and EnumerationNamedValues tabs as TSV files.

### Run uml2semantics using TSV files
Assuming you have downloaded uml2semantics to a `$uml2semantics` directory (you need to replace `$uml2semantics` with your 
directory name), the following will generate the employer ontology from the TSV files of the `employer-generalization`
scenario as `employer.owl` in the current directory, with the SHACL shapes graph beside it as
`employer-shape.ttl`:

```
java -jar uml2semantics.jar \
-c "$uml2semantics/src/test/resources/scenarios/employer-generalization/input/tsv/Classes.tsv" \
-a "$uml2semantics/src/test/resources/scenarios/employer-generalization/input/tsv/Attributes.tsv" \
-e "$uml2semantics/src/test/resources/scenarios/employer-generalization/input/tsv/Enumerations.tsv" \
-n "$uml2semantics/src/test/resources/scenarios/employer-generalization/input/tsv/EnumerationNamedValues.tsv" \
-o "employer" \
-p "emp:http://uml2semantics.org/examples/employer#" \
-i "http://uml2semantics.org/examples/employer/v.0.1" 
```

### Where the employer models live
The employer models used in this quick start are the scenarios the tests run, under
[`src/test/resources/scenarios`](./src/test/resources/scenarios). Each scenario is one model in up to two encodings:

| Directory | What it holds |
|-----------|---------------|
| `input/tsv` | The TSV files of the model |
| `input/xmi/sparx` | The XMI exports of the model, as generated by Enterprise Architect |
| `source-models` | The Enterprise Architect models the exports were generated from, and a diagram of each as PNG |
| `expected` | The ontology `<name>.owl` and the SHACL shapes graph `<name>-shape.ttl` each input translates to, which the tests check |

There are two scenarios: `simple-employer` and `employer-generalization`. The latter has an export for each
combination of generalization set constraints, and one without a generalization set.

### Run uml2semantics using XMI file
Consider the following example:

![UML class diagram](./src/test/resources/scenarios/employer-generalization/source-models/Employer-WithGeneralizationSet-CompleteOverlapping.png).

Classes, attributes, generalizations, enumerations and associations are read from the XMI file. An
association becomes an attribute of the class it is drawn from, named by the association and typed
by the class or enumeration it is drawn to. What is read and how is specified in the
[XMI enumerations specification](./docs/specs/xmi-enumerations.md) and the
[XMI associations specification](./docs/specs/xmi-associations.md).

Assuming your in the `$uml2semantics` directory where you have cloned uml2semantics and downloaded the uml2semantics.jar,
you can read the example XMI as generated by Enterprise Architect using the following:

```
java -jar uml2semantics.jar \
-m "./src/test/resources/scenarios/employer-generalization/input/xmi/sparx/WithGeneralizationSet-CompleteOverlapping.xml" \
-o "./Employer-WithGeneralizationSet-CompleteOverlapping" \
-p "emp:http://uml2semantics.org/examples/employer#" \
-i "http://uml2semantics.org/examples/employer/v.0.1" 

```
This writes the ontology to `./Employer-WithGeneralizationSet-CompleteOverlapping.owl` and the SHACL shapes graph
to `./Employer-WithGeneralizationSet-CompleteOverlapping-shape.ttl`.


# SHACL shapes graph
Beside the ontology, uml2semantics writes a [SHACL](https://www.w3.org/TR/shacl/) shapes graph in Turtle, to
`<name>-shape.ttl`. The ontology says what the classes of a diagram mean. The shapes graph says what data about them
must look like, so that data can be checked against the diagram. Use `-g owl` or `-g shacl` to write one of the two
files only.

For the employer example above, `employer-shape.ttl` has this shape for `Employee`:

```turtle
emp-shape:EmployeeShape a sh:NodeShape ;
  sh:targetClass emp:Employee ;
  rdfs:label "Employee" ;
  sh:property [
    sh:path <http://uml2semantics.org/examples/employer#Employee/employedBy> ;
    sh:name "employedBy" ;
    sh:class emp:Employer ;
    sh:minCount 1 ;
    sh:maxCount 1
  ] ;
  sh:property [
    sh:path <http://uml2semantics.org/examples/employer#Employee/renumeration> ;
    sh:name "renumeration" ;
    sh:class emp:Renumeration ;
    sh:minCount 1 ;
    sh:maxCount 1
  ] .
```

What is written:

- **A class** becomes a node shape that targets the class and every descendant of it. An employee is therefore
  validated against the shape of `Employee` and the shape of `Person`.
- **An attribute** becomes a property shape of the shape of its class. Its type becomes `sh:datatype` or `sh:class`,
  and its multiplicity `sh:minCount` and `sh:maxCount`.
- **An enumeration** becomes a node shape with `sh:in` over its values, and an attribute typed by it gets the same
  `sh:in`.
- **A generalization set** that is complete, disjoint or both becomes `sh:xone`, `sh:or` or `sh:not` on the shape of
  its parent.
- **Classes that are not part of a generalization set** are taken to be disjoint, as in the ontology. This is one
  shape, and `--no-shacl-global-disjointness` leaves it out.

Shapes are named under a prefix of their own, so that a shape never takes the IRI of a class. Without `-s` it is made
from the ontology prefix: `emp:http://uml2semantics.org/examples/employer#` gives
`emp-shape:http://uml2semantics.org/examples/employer/shapes#`. The shapes graph names itself with the IRI of that
prefix, `http://uml2semantics.org/examples/employer/shapes`.

The shapes graph is meant to validate data together with the ontology, ideally in a triple store that uses the
ontology to infer what the data leaves unsaid. `sh:class` reads the class hierarchy from the graph that is validated:
without the ontology, a value that is only said to be an `Employee` is not seen to be a `Person`.

The full rules are in the [SHACL shapes specification](./docs/specs/shacl-shapes.md).

# Run uml2semantics using XMI and TSV files
You can provide both TSV and XMI input together. Use the `--overrides` option to control which source
takes precedence when both define the same class or attribute. The default is `TSV`, meaning TSV values
override XMI values.

```
java -jar uml2semantics.jar \
-m "./src/test/resources/scenarios/employer-generalization/input/xmi/sparx/WithGeneralizationSet-CompleteOverlapping.xml" \
-c "./examples/xmi/sparx/Employer - Classes.tsv" \
-a "./examples/xmi/sparx/Employer - Attributes.tsv" \
--overrides TSV \
-o "./Employer-WithGeneralizationSet-CompleteOverlapping-TSVOverrides" \
-p "emp:http://uml2semantics.org/examples/employer#" \
-x "schema:http://schema.org/" \
-i "http://uml2semantics.org/examples/employer/v.0.1" 
```

The XMI file is the export of the scenario used above. The two TSV files hold only the overrides, and are in
`./examples/xmi/sparx`. They use the `schema` prefix in curies, which is why it is configured with `-x`.
The resulting ontology is written to `./Employer-WithGeneralizationSet-CompleteOverlapping-TSVOverrides.owl`, and the
SHACL shapes graph to `./Employer-WithGeneralizationSet-CompleteOverlapping-TSVOverrides-shape.ttl`.
Due to the use of the override, instead of having `http://uml2semantics.org/examples/employer#Person` as the IRI of the 
Person class, it is now `http://schema.org/Person`. We can do something similar for the name attribute of Person, where 
we may want to rather make use of1 Schema.org's givenName. This is of use where existing UML class diagrams need to be integrated with 
linked data. Such overrides are not limited to curies only. It can be anything that can be specified via TSV and could 
include additional classes and attributes.

## DCAT version 2 Example
Initial DCAT version 2 example is defined [here](./examples/dcat2/README.md). 

# Releasing
Releases are automated and described in [ADR 0001](docs/adr/0001-automated-releases-from-main.md).
Nothing is tagged or uploaded by hand. To release:

1. Open a pull request that sets `ThisBuild / version` in `build.sbt` to the new version and moves the
   `[Unreleased]` notes in [CHANGELOG.md](CHANGELOG.md) under a heading
   `## [MAJOR.MINOR.PATCH] - YYYY-MM-DD - Release title`. Leave an empty `[Unreleased]` heading above it.
2. CI checks that `build.sbt` and `CHANGELOG.md` agree and that the tests pass.
3. Merge. The Release workflow tags the merge commit, builds the jar, publishes the GitHub release with the
   CHANGELOG section as its notes, and Zenodo archives the release and mints its DOI.

A merge that does not change the version is not a release.
