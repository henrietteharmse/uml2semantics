package org.uml2semantics.cases.shacl

import org.uml2semantics.diagnostics.DiagnosticCode.ShapeIRIConflict
import org.uml2semantics.diagnostics.DiagnosticSeverity.Error

/**
 * Cases for the node shape of a class: rules 4 to 8 of `docs/specs/shacl-shapes.md`.
 *
 * Rule 7, that shapes are open, has no case of its own. The person shape of `SpecificationSuite`
 * shows it: Calvin has a birth date the diagram does not mention, and it is not reported.
 */
class ClassSuite extends ShapesSuite:

  test("a class becomes a node shape that targets it, with its label and definition") {
    assertNoDiagnostics(runShapesCase("shacl/class/label-and-definition"))
  }

  test("a class without a definition or attributes still gets a shape") {
    assertNoDiagnostics(runShapesCase("shacl/class/without-definition"))
  }

  test("a class built on the fly gets a shape") {
    assertNoDiagnostics(runShapesCase("shacl/class/built-on-the-fly"))
  }

  test("the shape of a class given by a name and a curie is named by the name, under the shapes prefix") {
    assertNoDiagnostics(runShapesCase("shacl/class/curie", Seq("-x", "foaf:http://xmlns.com/foaf/0.1/")))
  }

  test("the shape of a class given by a curie only is named by what follows the prefix of the curie") {
    assertNoDiagnostics(runShapesCase("shacl/class/curie-only", Seq("-x", "foaf:http://xmlns.com/foaf/0.1/")))
  }

  test("a class named as the shape of another is no conflict when the shapes have a prefix of their own") {
    assertNoDiagnostics(runShapesCase("shacl/class/shape-iri-conflict"))
  }

  test("two classes whose shapes would have one IRI get no shape, and are reported once") {
    val result = runShapesCase("shacl/class/shared-shape-iri", Seq("-x", "foaf:http://xmlns.com/foaf/0.1/"))
    assertDiagnostics(result, Error -> ShapeIRIConflict)
  }

  test("a shape that would take the IRI of a class is not written") {
    val result = runShapesCaseAgainst("shacl/class/shape-iri-conflict", "same-prefix", shapesBesideClasses)
    assertDiagnostics(result, Error -> ShapeIRIConflict)
  }
