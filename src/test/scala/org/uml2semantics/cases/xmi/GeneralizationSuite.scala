package org.uml2semantics.cases.xmi

import org.uml2semantics.Uml2SemanticsSuite
import org.uml2semantics.diagnostics.DiagnosticCode.CompleteGeneralizationSetWithOneChild
import org.uml2semantics.diagnostics.DiagnosticSeverity.Warning

/**
 * Cases for a generalization set with one child, read from XMI because TSV cannot say that a set
 * is complete or disjoint. They follow the writer `CONTEXT.md` and decision 12 of
 * `docs/specs/shacl-shapes.md`. What the shapes graph says of the same diagrams is pinned by the
 * group `shacl/generalization`.
 */
class GeneralizationSuite extends Uml2SemanticsSuite:

  test("complete and disjoint with one child: the parent is equivalent to the child, with a warning") {
    val result = runCase("xmi/generalization/single-child-complete-disjoint")
    assertDiagnostics(result, Warning -> CompleteGeneralizationSetWithOneChild)
  }

  test("complete and overlapping with one child: the parent is equivalent to the child, with a warning") {
    val result = runCase("xmi/generalization/single-child-complete-overlapping")
    assertDiagnostics(result, Warning -> CompleteGeneralizationSetWithOneChild)
  }

  test("incomplete with one child: the subclass axiom and nothing more") {
    assertNoDiagnostics(runCase("xmi/generalization/single-child-incomplete-disjoint"))
  }

  test("a complete generalization set with one child is reported once when both files are written") {
    val result = runCase("xmi/generalization/single-child-complete-disjoint")
    assert(result.owlOntologyFile.isDefined && result.shaclShapesFile.isDefined)
    assertEquals(result.codes.count(_ == CompleteGeneralizationSetWithOneChild), 1)
    val message = result.warnings.head.message
    assert(message.contains("'Person'") && message.contains("'Employee'"), message)
  }
