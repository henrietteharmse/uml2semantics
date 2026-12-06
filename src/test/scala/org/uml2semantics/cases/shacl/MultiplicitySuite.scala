package org.uml2semantics.cases.shacl

import org.uml2semantics.diagnostics.DiagnosticCode.{MaxBelowMin, UnboundedMinMultiplicity}
import org.uml2semantics.diagnostics.DiagnosticSeverity.Error

/**
 * Cases for translating a multiplicity into `sh:minCount` and `sh:maxCount`: rules 18 to 20 of
 * `docs/specs/shacl-shapes.md`, one case for each row of the table under rule 19. They mirror the
 * multiplicity cases of the TSV group, which pin what the same multiplicities become in OWL.
 */
class MultiplicitySuite extends ShapesSuite:

  test("[1,1] becomes a min and a max of one") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/exact-one"))
  }

  test("blank bounds become a min and a max of one") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/blank-bounds"))
  }

  test("[2,2] becomes a min and a max of two") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/exact-two"))
  }

  test("[1,5] becomes a min and a max") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/range"))
  }

  test("[0,3] becomes a max only") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/zero-to-three"))
  }

  test("[0,0] becomes a max of zero") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/zero-zero"))
  }

  test("[2,*] becomes a min only") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/two-to-unbounded"))
  }

  test("[0,*] writes no count") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/zero-to-unbounded"))
  }

  test("[*,*] writes no count") {
    assertNoDiagnostics(runShapesCase("shacl/multiplicity/unbounded-both"))
  }

  test("[*,3] writes no count and keeps the property shape") {
    val result = runShapesCase("shacl/multiplicity/unbounded-min")
    assertDiagnostics(result, Error -> UnboundedMinMultiplicity)
  }

  test("an inverted multiplicity writes no count and keeps the property shape") {
    val result = runShapesCase("shacl/multiplicity/max-below-min")
    assertDiagnostics(result, Error -> MaxBelowMin)
  }
