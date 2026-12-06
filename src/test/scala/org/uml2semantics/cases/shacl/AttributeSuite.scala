package org.uml2semantics.cases.shacl

/** Cases for the property shape of an attribute: rules 9 to 11 of `docs/specs/shacl-shapes.md`. */
class AttributeSuite extends ShapesSuite:

  test("an attribute becomes a property shape with its path, label and definition") {
    assertNoDiagnostics(runShapesCase("shacl/attribute/name-and-definition"))
  }

  test("an attribute given by a curie alone has the curie as its path and as its label") {
    assertNoDiagnostics(runShapesCase("shacl/attribute/curie-only"))
  }

  test("attributes of two classes with the same curie each get a property shape of their own") {
    val result = runShapesCase("shacl/attribute/same-curie-in-two-classes")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/attribute/same-curie-in-two-classes", result,
      ("ex:Solaris", "ex:title", "sh:MaxCountConstraintComponent"),
      ("ex:Solaris", "ex:title", "sh:DatatypeConstraintComponent"))
  }
