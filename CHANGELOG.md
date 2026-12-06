# Changelog

All notable changes to uml2semantics are recorded here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/) and versions follow
[Semantic Versioning](https://semver.org/).

Releases are cut by automation. A pull request that bumps the version in
`build.sbt` and adds the matching section below becomes a GitHub release when it
is merged into `main`. The heading format is

    ## [MAJOR.MINOR.PATCH] - YYYY-MM-DD - Release title

The release title is optional and becomes the name of the GitHub release. The
section body becomes the release notes, followed by the list of merged pull
requests that GitHub generates.

## [0.2.0] - 2026-12-06 - SHACL shapes graph

Command lines written for an earlier version need two changes: `-o` now takes a
name without an extension, and `--no-global-disjointness` has a new name. Both
are described under Changed.

### Added

- A SHACL shapes graph. Beside the ontology, the tool writes a
  [SHACL](https://www.w3.org/TR/shacl/) shapes graph in Turtle from the same
  diagram, which data about the classes of the diagram can be validated
  against. A class becomes a node shape that targets the class and its
  descendants, an attribute a property shape with its type and multiplicity,
  an enumeration `sh:in` over its values, and a generalization set `sh:xone`,
  `sh:or` or `sh:not` on the shape of its parent. The rules are in
  `docs/specs/shacl-shapes.md`.
- `-g`, `--generate` chooses what is written: `owl`, `shacl`, or both
  separated by a comma. Both are written by default.
- `-s`, `--shapesPrefix` gives the prefix the shapes and the shapes graph are
  named under. By default it is made from the ontology prefix:
  `emp:http://example.com/employer#` gives
  `emp-shape:http://example.com/employer/shapes#`.
- `--no-shacl-global-disjointness` leaves the default disjointness assumption
  out of the shapes graph, as `--no-owl-global-disjointness` does for the
  ontology.
- A warning, `OutputNameHasExtension`, when the name given with `-o` ends in
  `.owl`, `.rdf` or `.ttl`. The files are still written, with the extension in
  their names.
- A warning, `CompleteGeneralizationSetWithOneChild`, when a generalization set
  that is complete has one child.

### Changed

- **Breaking.** `-o` takes the name of the files to write, without an
  extension, and no longer the ontology file. `-o out/employer` writes
  `out/employer.owl` and `out/employer-shape.ttl`. A command line that still
  passes `-o employer.owl` writes `employer.owl.owl`, and is warned about. The
  long form is now `--output`. `--ontology` is no longer accepted.
- **Breaking.** `--no-global-disjointness` is now
  `--no-owl-global-disjointness`, and applies to the ontology only. The old
  name is no longer accepted.
- Both the ontology and the shapes graph are written unless `-g` says
  otherwise. Use `-g owl` to write the ontology only, as before.
- A generalization set that is complete and has one child makes the parent
  equivalent to that child: `EquivalentClasses(Parent, Child)`. For a complete
  and disjoint set the ontology used to have a disjoint union of the one
  child, which is not valid OWL 2, and for a complete and overlapping set it
  had nothing.
- An attribute without a type is left out of the ontology, and of the shapes
  graph. It used to become an object property with a domain and no range,
  which was a guess: nothing in the diagram says whether it is an object
  property or a data property. The restriction its multiplicity put on the
  class is gone with it. The attribute is still reported as
  `BlankAttributeType`, so give it a type to have it translated.

## [0.1.2] - Cleanup of examples and citation
- Cleaned up examples and corrected citation.

## [0.1.1]

### Added

- `--no-enumeration-values` leaves the values of enumerations out of the
  ontology. An enumeration is still translated to a class, so attributes typed
  by it keep their range, but no individuals and no one-of are written. The
  values are still read. The one-of of every enumeration adds nominals, which
  can make reasoning over a model with many enumerations very slow.

## [0.1.0] - 2026-11-27 - Automated releases and Zenodo archiving

No change to the translation itself; this release introduces the release
process it is published with.

### Added

- Continuous integration on GitHub Actions: every pull request and push to
  `main` runs the test suite and builds the assembly jar.
- Automated releases: merging a version bump into `main` tags the commit and
  publishes a GitHub release carrying `uml2semantics.jar`, a versioned copy and
  a `SHA256SUMS` file.
- `CITATION.cff` with citation metadata; releases are archived on Zenodo, which
  mints a DOI for each one.
- ADR 0001 in `docs/adr/` recording the release strategy.

### Changed

- The documented Java requirement is now 17 or newer, which Apache Jena 5 has
  required all along.

## [0.0.5] - 2026-11-26 - Support for enumerations in both TSV and XMI formats

### Added

- Enumerations are read from both TSV and XMI input and translated to a class
  equivalent to the one-of of its values.

## [0.0.4] - 2026-02-28 - XMI support for classes and attributes

### Added

- XMI input alongside TSV, tested against Enterprise Architect 17.1 exports.
- Generalization sets with overlapping/disjoint and incomplete/complete
  settings.

## [0.0.3] - 2023-11-22

### Added

- Enumerations.

## [0.0.2] - 2023-08-28

### Changed

- Relaxed attribute types. Previously an attribute type had to be an XML
  Schema datatype or a UML class; it may now be a CURIE in a configured prefix,
  for example `foaf:Document` with `-x "foaf:http://xmlns.com/foaf/0.1/"`.
- An attribute no longer needs a type, as for the DCAT v2 `dct:relation`
  attribute of `dcat:Relationship`.

## [0.0.1] - 2023-07-24

First release of uml2semantics.

[Unreleased]: https://github.com/henrietteharmse/uml2semantics/compare/v0.2.0...HEAD
[0.2.0]: https://github.com/henrietteharmse/uml2semantics/compare/v0.1.2...v0.2.0
[0.1.0]: https://github.com/henrietteharmse/uml2semantics/compare/v0.0.5...v0.1.0
[0.0.5]: https://github.com/henrietteharmse/uml2semantics/compare/v0.0.4...v0.0.5
[0.0.4]: https://github.com/henrietteharmse/uml2semantics/compare/v0.0.3...v0.0.4
[0.0.3]: https://github.com/henrietteharmse/uml2semantics/compare/v0.0.2...v0.0.3
[0.0.2]: https://github.com/henrietteharmse/uml2semantics/compare/v0.0.1...v0.0.2
[0.0.1]: https://github.com/henrietteharmse/uml2semantics/releases/tag/v0.0.1
