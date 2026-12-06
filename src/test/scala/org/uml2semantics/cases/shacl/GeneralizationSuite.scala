package org.uml2semantics.cases.shacl

import org.uml2semantics.diagnostics.DiagnosticCode.{CompleteGeneralizationSetWithOneChild, GlobalDisjointnessRelaxed}
import org.uml2semantics.diagnostics.DiagnosticSeverity.Warning

/**
 * Cases for generalization: rules 26 to 31 of `docs/specs/shacl-shapes.md`.
 *
 * The hierarchy itself (rule 26) is read from TSV. The constraints of a generalization set (rules
 * 27 to 31) are read from XMI, because TSV cannot state them: a generalization set read from TSV
 * is always incomplete and overlapping.
 *
 * The data graphs type each node by every class it is meant to be an instance of, and say nothing
 * about the hierarchy unless a case is about that. `sh:class` takes the hierarchy from the graph
 * that is validated (decision 8 of the specification), which is why data is validated together
 * with the ontology. Typing each node in full stands in for that here.
 */
class GeneralizationSuite extends ShapesSuite:

  private val missingName = "sh:MinCountConstraintComponent"

  test("the shape of a class targets every descendant of the class") {
    val result = runShapesCase("shacl/generalization/descendants")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/generalization/descendants", result,
      ("ex:Eve", "ex:name", missingName),
      ("ex:Mia", "ex:name", missingName),
      ("ex:Mia", "ex:employeeNumber", missingName))
  }

  test("a node that several targets of a shape select is validated against it once") {
    val result = runShapesCase("shacl/generalization/descendants")
    assertValidationResultsOf("shacl/generalization/descendants", "data-with-hierarchy", result,
      ("ex:Eve", "ex:name", missingName),
      ("ex:Mia", "ex:name", missingName),
      ("ex:Mia", "ex:employeeNumber", missingName))
  }

  test("a class with several parents is a target of the shape of each of them") {
    val result = runShapesCase("shacl/generalization/multiple-parents")
    assertDiagnostics(result, Warning -> GlobalDisjointnessRelaxed)
    assertValidationResults("shacl/generalization/multiple-parents", result,
      ("ex:Eve", "ex:name", missingName),
      ("ex:Eve", "ex:trade", missingName))
  }

  test("complete and disjoint: an instance of the parent is an instance of exactly one child") {
    val result = runShapesCase("shacl/generalization/complete-disjoint")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/generalization/complete-disjoint", result,
      ("ex:Carol", "", "sh:XoneConstraintComponent"),
      ("ex:Dave", "", "sh:XoneConstraintComponent"))
  }

  test("complete and overlapping: an instance of the parent is an instance of at least one child") {
    val result = runShapesCase("shacl/generalization/complete-overlapping")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/generalization/complete-overlapping", result,
      ("ex:Carol", "", "sh:OrConstraintComponent"))
  }

  test("incomplete and disjoint: no node is an instance of two children, pair by pair") {
    val result = runShapesCase("shacl/generalization/incomplete-disjoint")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/generalization/incomplete-disjoint", result,
      ("ex:Dave", "", "sh:NotConstraintComponent"),
      ("ex:Erin", "", "sh:NotConstraintComponent"),
      ("ex:Erin", "", "sh:NotConstraintComponent"),
      ("ex:Erin", "", "sh:NotConstraintComponent"))
  }

  test("incomplete and overlapping: nothing is asked") {
    val result = runShapesCase("shacl/generalization/incomplete-overlapping")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/generalization/incomplete-overlapping", result)
  }

  test("complete and disjoint with one child: an instance of the parent is an instance of the child") {
    val result = runShapesCase("shacl/generalization/single-child")
    assertDiagnostics(result, Warning -> CompleteGeneralizationSetWithOneChild)
    assertValidationResults("shacl/generalization/single-child", result,
      ("ex:Carol", "", "sh:ClassConstraintComponent"))
  }

  test("complete and overlapping with one child: an instance of the parent is an instance of the child") {
    val result = runShapesCase("shacl/generalization/single-child-complete-overlapping")
    assertDiagnostics(result, Warning -> CompleteGeneralizationSetWithOneChild)
    assertValidationResults("shacl/generalization/single-child-complete-overlapping", result,
      ("ex:Carol", "", "sh:ClassConstraintComponent"))
  }

  test("incomplete with one child: nothing is asked") {
    val result = runShapesCase("shacl/generalization/single-child-incomplete")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/generalization/single-child-incomplete", result)
  }
