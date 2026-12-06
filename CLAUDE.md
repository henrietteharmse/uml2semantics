# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

uml2semantics translates UML class diagrams into OWL 2 ontologies. It accepts input as TSV files (for classes, attributes, enumerations) or XMI files (from tools like Enterprise Architect), and outputs OWL ontologies in RDF/XML format. The project assumes conceptual UML models (no interfaces, access modifiers, or operations).

## Build & Run Commands

- **Compile**: `sbt clean compile`
- **Test**: `sbt test` (munit). Two kinds of test, both driving the real CLI entry point: *cases* in `src/test/resources/cases/<format>/<group>/` isolate one behaviour each against a hand-authored golden in OWL Functional Syntax, and *scenarios* in `src/test/resources/scenarios/` check that a realistic model composes. Suites run sequentially because the model caches are global mutable singletons — see `src/test/CONTEXT.md`.
- **Build assembly JAR**: `sbt assembly` (outputs `target/scala-3.6.3/uml2semantics.jar`)
- **Run**: `java -jar target/scala-3.6.3/uml2semantics.jar [options]`
- **Manual test**: `./runTest.sh` (runs a sample XMI-to-OWL translation)
- **Release**: automated. A pull request bumps `ThisBuild / version` in `build.sbt` and adds the matching `CHANGELOG.md` section; merging it into `main` tags, builds and publishes the GitHub release, which Zenodo archives. Never tag or upload by hand. See `docs/adr/0001-automated-releases-from-main.md`.

Additional scenarios can also be tested manually via `runTest.sh` by comparing output OWL files against expected outputs in `src/test/resources/`.

## Tech Stack

- Scala 3.6.3, SBT 1.10.7
- OWL API 5.5.1 for ontology generation
- Apache Jena 5.3.0 for RDF support
- scopt for CLI argument parsing
- scala-csv for TSV reading
- Requires Java 17+ (Apache Jena 5 needs it)

## Architecture

The pipeline follows a **Read → Cache → Write** pattern:

### Entry Point
`Main.scala` — parses CLI args via scopt, routes to appropriate reader(s), then invokes the OWL writer. Entry point is `@main def uml2owl`.

### Readers (`reader/`)
- **TSVReader** — reads tab-separated files for classes, attributes, enumerations
- **XMIReader** — parses XMI/XML using the DOM (handles Enterprise Architect exports): classes, generalizations, enumerations, attributes, and associations, each of which becomes an attribute of its source class. Specified in `docs/specs/xmi-enumerations.md` and `docs/specs/xmi-associations.md`.
- **ReaderHelper** — shared logic for populating parent-child (generalization) relationships
- When both TSV and XMI are provided, the `--overrides` flag controls processing order (which source takes precedence)

### Model & Caches (`model/`, `model/cache/`)
Readers populate global mutable caches rather than returning data:
- **ClassCache / ClassIdentityCache** — stores UML classes
- **AttributeCache / AttributeIdentityCache** — stores UML attributes
- **EnumerationCache** — stores UML enumerations, each holding its values
- Key model types: `UMLClass`, `UMLAttribute`, `UMLEnumeration`, `LabeledIRI`, `PrefixNamespace`, `SupportedDataType`
- `UMLClass` supports generalization sets with covering (complete/incomplete) and disjointness constraints

### Writer (`writer/`)
- **UML2OWLWriter** — reads from caches, generates OWL 2 ontology using OWL API. Handles all four generalization set constraint combinations (complete/incomplete × disjoint/overlapping), and translates an enumeration to a class equivalent to the one-of of its values.
- **UML2SHACLWriter** — SHACL output (in development)

### Utilities
- `inline/Code.scala` — debug/error logging with source location info via `sourcecode` library
- `Input.scala` — `InputParameters` case class and `Overrides` enum

## Key CLI Parameters

| Flag | Purpose |
|------|---------|
| `-c` | TSV classes file |
| `-a` | TSV attributes file |
| `-e` | TSV enumerations file |
| `-n` | TSV enumeration values file |
| `-m` | XMI input file |
| `-o` | Name of the files to write, without an extension (required): `<name>.owl` and `<name>-shape.ttl` |
| `-g` | What to write: `owl`, `shacl` or both (the default) |
| `-i` | Ontology IRI (required) |
| `-p` | Ontology prefix as `name:iri` |
| `-x` | Additional prefixes (comma-separated CURIEs) |
| `--overrides` | `XMI` or `TSV` — which source overrides when both provided |
| `--no-owl-global-disjointness` | Disables, in the ontology, pairwise disjointness of classes outside generalization sets |
| `--no-enumeration-values` | Writes an enumeration as a class without its values; the values are still read into the model |

## Agent skills

### Issue tracker

Issues are tracked on GitHub (`henrietteharmse/uml2semantics`) via the `gh` CLI. See `docs/agents/issue-tracker.md`.

### Triage labels

The five canonical triage labels are used as-is (`needs-triage`, `needs-info`, `ready-for-agent`, `ready-for-human`, `wontfix`). See `docs/agents/triage-labels.md`.

### Domain docs

Multi-context: `CONTEXT-MAP.md` at the repo root points to per-context `CONTEXT.md` files for model, reader, and writer. See `docs/agents/domain.md`.
