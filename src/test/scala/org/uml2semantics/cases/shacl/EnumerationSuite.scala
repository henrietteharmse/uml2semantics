package org.uml2semantics.cases.shacl

import org.uml2semantics.diagnostics.DiagnosticCode.{EnumerationWithoutValues, ShapeIRIConflict}
import org.uml2semantics.diagnostics.DiagnosticSeverity.{Error, Warning}

/**
 * Cases for enumerations: rules 21 to 25 of `docs/specs/shacl-shapes.md`. The example of §4.8.3 of
 * the SHACL specification, an attribute whose values are curies, is in `SpecificationSuite`.
 */
class EnumerationSuite extends ShapesSuite:

  test("an enumeration becomes a node shape that lists its values in the order of their IRIs") {
    val result = runShapesCase("shacl/enumeration/node-shape")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/enumeration/node-shape", result,
      ("ex:Yearly", "", "sh:InConstraintComponent"))
  }

  test("an attribute typed by an enumeration lists the values and asks for no class") {
    val result = runShapesCase("shacl/enumeration/attribute")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/enumeration/attribute", result,
      ("ex:Second", "ex:Renumeration/paymentSchedule", "sh:InConstraintComponent"),
      ("ex:Third", "ex:Renumeration/paymentSchedule", "sh:MinCountConstraintComponent"))
  }

  test("an enumeration without values is asked for as a class is") {
    val result = runShapesCase("shacl/enumeration/without-values")
    assertDiagnostics(result, Warning -> EnumerationWithoutValues)
    assertValidationResults("shacl/enumeration/without-values", result,
      ("ex:Second", "ex:status", "sh:ClassConstraintComponent"))
  }

  test("--no-enumeration-values does not take the values out of the shapes graph") {
    assertNoDiagnostics(runShapesCase("shacl/enumeration/no-enumeration-values", Seq("--no-enumeration-values")))
  }

  test("a value is listed by the IRI it has in the ontology") {
    assertNoDiagnostics(runShapesCase("shacl/enumeration/unsafe-value-name"))
  }

  test("the shape of an enumeration given by a name and a curie is named by the name, under the shapes prefix") {
    assertNoDiagnostics(runShapesCase("shacl/enumeration/curie", Seq("-x", "vocab:http://example.org/vocab#")))
  }

  test("the shape of an enumeration given by a curie only is named by what follows the prefix of the curie") {
    assertNoDiagnostics(runShapesCase("shacl/enumeration/curie-only", Seq("-x", "vocab:http://example.org/vocab#")))
  }

  test("a class named as the shape of an enumeration is no conflict when the shapes have a prefix of their own") {
    assertNoDiagnostics(runShapesCase("shacl/enumeration/shape-iri-conflict"))
  }

  test("the shape of an enumeration that would take the IRI of a class is not written") {
    val result = runShapesCaseAgainst("shacl/enumeration/shape-iri-conflict", "same-prefix", shapesBesideClasses)
    assertDiagnostics(result, Error -> ShapeIRIConflict)
  }
