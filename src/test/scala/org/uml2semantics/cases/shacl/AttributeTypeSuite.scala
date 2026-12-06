package org.uml2semantics.cases.shacl

import org.uml2semantics.diagnostics.DiagnosticCode.BlankAttributeType
import org.uml2semantics.diagnostics.DiagnosticSeverity.Warning

/**
 * Cases for the type of an attribute: rules 13, 15 and 16 of `docs/specs/shacl-shapes.md`.
 *
 * A supported datatype (rule 12) and a class of the diagram (rule 14) are the examples of §4.1.2
 * and §4.1.1 of the SHACL specification, in `SpecificationSuite`. An enumeration (rule 17) is in
 * `EnumerationSuite`.
 */
class AttributeTypeSuite extends ShapesSuite:

  test("rdfs:Literal becomes a node kind, which any literal satisfies") {
    val result = runShapesCase("shacl/attribute-type/literal")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/attribute-type/literal", result,
      ("ex:Bob", "ex:note", "sh:NodeKindConstraintComponent"))
  }

  test("an attribute without a type gets no property shape, and is warned about") {
    val result = runShapesCase("shacl/attribute-type/untyped")
    assertDiagnostics(result, Warning -> BlankAttributeType)
    assertValidationResults("shacl/attribute-type/untyped", result)
  }

  test("a curie naming an external class becomes sh:class, and the class gets no shape") {
    assertNoDiagnostics(runShapesCase("shacl/attribute-type/curie", Seq("-x", "foaf:http://xmlns.com/foaf/0.1/")))
  }
