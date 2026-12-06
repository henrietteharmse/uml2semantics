package org.uml2semantics.cases.shacl

/**
 * Cases taken from the examples of the SHACL specification, https://www.w3.org/TR/shacl/. Each
 * models what the example constrains as a class diagram, and validates the data graph of the
 * example against the shapes the tool writes for it.
 *
 * An example is adapted in three ways only. Its focus nodes are typed, because a diagram cannot
 * name a node as `sh:targetNode` does. What a diagram cannot say is left out, with the results
 * that depend on it. And an attribute is given a type where the example has none.
 *
 * The cases are translated with the shapes prefix set to the ontology prefix, so that their shapes
 * have the IRIs the examples give them: `ex:PersonShape`.
 */
class SpecificationSuite extends ShapesSuite:

  private def runSpecificationCase(caseName: String) = runShapesCase(caseName, shapesBesideClasses)

  test("§1.4: the person shape reports a second ssn and an employer that is not a company") {
    val result = runSpecificationCase("shacl/specification/person-shape")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/specification/person-shape", result,
      ("ex:Bob", "ex:ssn", "sh:MaxCountConstraintComponent"),
      ("ex:Calvin", "ex:worksFor", "sh:ClassConstraintComponent"))
  }

  test("§4.1.1: sh:class reports a value that is not typed by the class") {
    val result = runSpecificationCase("shacl/specification/class")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/specification/class", result,
      ("ex:Carol", "ex:address", "sh:ClassConstraintComponent"))
  }

  test("§4.1.2: sh:datatype reports a string, and an xsd:int where an xsd:integer is asked for") {
    val result = runSpecificationCase("shacl/specification/datatype")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/specification/datatype", result,
      ("ex:Bob", "ex:age", "sh:DatatypeConstraintComponent"),
      ("ex:Carol", "ex:age", "sh:DatatypeConstraintComponent"))
  }

  test("§4.2.1: sh:minCount reports a missing value") {
    val result = runSpecificationCase("shacl/specification/min-count")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/specification/min-count", result,
      ("ex:Bob", "ex:name", "sh:MinCountConstraintComponent"))
  }

  test("§4.2.2: sh:maxCount accepts a single value") {
    val result = runSpecificationCase("shacl/specification/max-count")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/specification/max-count", result)
  }

  test("§4.8.3: sh:in accepts a value of the enumeration and reports any other") {
    val result = runSpecificationCase("shacl/specification/in")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/specification/in", result,
      ("ex:StormPony", "ex:color", "sh:InConstraintComponent"))
  }

  test("§2.1.3.2: a node typed by a child is checked against the shape of the parent") {
    val result = runSpecificationCase("shacl/specification/target-class")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/specification/target-class", result,
      ("ex:Who", "ex:name", "sh:MinCountConstraintComponent"))
  }

  test("§2.1.3.2: the same holds when the data graph does not say that the child is a subclass") {
    val result = runSpecificationCase("shacl/specification/target-class")
    assertValidationResultsOf("shacl/specification/target-class", "data-without-subclass", result,
      ("ex:Who", "ex:name", "sh:MinCountConstraintComponent"))
  }
