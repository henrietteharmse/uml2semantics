package org.uml2semantics.cases.shacl

import org.uml2semantics.diagnostics.DiagnosticCode.GlobalDisjointnessRelaxed
import org.uml2semantics.diagnostics.DiagnosticSeverity.Warning
import org.uml2semantics.utility.{OntologyAssertions, ShapesAssertions}
import org.uml2semantics.{TranslationResult, translateFromArguments}

import java.io.File

/**
 * Cases for the default disjointness assumption in the shapes graph: rule 32 of
 * `docs/specs/shacl-shapes.md`, and the two switches of its "Command line" section.
 *
 * The case where fewer than two classifiers are covered, and no shape is written, is pinned by
 * every single-class case of the other suites and not repeated here. A class together with an
 * enumeration is the `attribute` case of `EnumerationSuite`.
 */
class DisjointnessSuite extends ShapesSuite:

  private val instanceOfTwo = "sh:XoneConstraintComponent"
  private val noOwl = "--no-owl-global-disjointness"
  private val noShacl = "--no-shacl-global-disjointness"

  test("two unrelated classes: no node is an instance of both") {
    val result = runShapesCase("shacl/disjointness/two-unrelated-classes")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/disjointness/two-unrelated-classes", result, ("ex:Odd", "", instanceOfTwo))
  }

  test("a class with a parent is not covered, and its parent still is") {
    val result = runShapesCase("shacl/disjointness/children-excluded")
    assertNoDiagnostics(result)
    assertValidationResults("shacl/disjointness/children-excluded", result, ("ex:Odd", "", instanceOfTwo))
  }

  test("classes that share a descendant are left out, and that is reported") {
    val result = runShapesCase("shacl/disjointness/shared-descendant")
    assertDiagnostics(result, Warning -> GlobalDisjointnessRelaxed)
    assertValidationResults("shacl/disjointness/shared-descendant", result, ("ex:Odd", "", instanceOfTwo))
  }

  test("enumerations that share a value are left out, and that is reported") {
    val result = runShapesCase("shacl/disjointness/shared-value")
    assertDiagnostics(result, Warning -> GlobalDisjointnessRelaxed)
    assertValidationResults("shacl/disjointness/shared-value", result, ("ex:Small", "", instanceOfTwo))
  }

  // --- The two switches ---------------------------------------------------------------------------

  /**
   * Translates a case with the arguments given, and without `-g` unless they have it. Each call
   * writes under a name of its own, so that what one run wrote cannot be read as another's.
   */
  private def translateCase(caseName: String, runName: String, arguments: String*): TranslationResult =
    val output = new File(outputRoot, s"$caseName-$runName")
    output.getParentFile.mkdirs()
    val allArguments = Seq("-i", ontologyIRI, "-p", examplePrefix, "-o", output.getPath) ++
      inputArgumentsOf(caseName) ++ arguments
    translateFromArguments(allArguments).getOrElse(
      fail(s"Case '$caseName': arguments could not be parsed: ${allArguments.mkString(" ")}"))

  /**
   * One row of the table of switches: both files are written with the switches given, and each
   * is compared with the golden that states the assumption or with the one that leaves it out.
   */
  private def assertSwitches(runName: String, switches: Seq[String], ontology: String, shapes: String): Unit =
    val caseName = "shacl/disjointness/switches"
    val result = translateCase(caseName, runName, switches*)
    assertNoDiagnostics(result)
    OntologyAssertions.assertOntologiesEqual(
      OntologyAssertions.loadOntology(result.owlOntologyFile.getOrElse(fail("No ontology was written"))),
      OntologyAssertions.loadOntology(caseFile(caseName, s"$ontology.ofn")))
    ShapesAssertions.assertGraphsEqual(
      ShapesAssertions.loadGraph(result.shaclShapesFile.getOrElse(fail("No shapes graph was written"))),
      ShapesAssertions.loadGraph(caseFile(caseName, s"$shapes.shapes.ttl")))

  test("without a switch both files state the assumption") {
    assertSwitches("neither", Seq.empty, ontology = "stated", shapes = "stated")
  }

  test("--no-owl-global-disjointness leaves it out of the ontology and not out of the shapes graph") {
    assertSwitches("no-owl", Seq(noOwl), ontology = "left-out", shapes = "stated")
  }

  test("--no-shacl-global-disjointness leaves it out of the shapes graph and not out of the ontology") {
    assertSwitches("no-shacl", Seq(noShacl), ontology = "stated", shapes = "left-out")
  }

  test("with both switches neither file states the assumption") {
    assertSwitches("both", Seq(noOwl, noShacl), ontology = "left-out", shapes = "left-out")
  }

  // --- When a relaxation is reported --------------------------------------------------------------

  private val relaxed = "shacl/disjointness/shared-descendant"

  test("a relaxation is reported once when both files state the assumption") {
    assertDiagnostics(translateCase(relaxed, "both-files"), Warning -> GlobalDisjointnessRelaxed)
  }

  test("a relaxation is reported when only the shapes graph states the assumption") {
    assertDiagnostics(translateCase(relaxed, "no-owl", noOwl), Warning -> GlobalDisjointnessRelaxed)
  }

  test("a relaxation is reported when only the ontology states the assumption") {
    assertDiagnostics(translateCase(relaxed, "no-shacl", noShacl), Warning -> GlobalDisjointnessRelaxed)
  }

  test("a relaxation is not reported when neither file states the assumption") {
    assertNoDiagnostics(translateCase(relaxed, "both-switches", noOwl, noShacl))
  }

  test("-g shacl with --no-shacl-global-disjointness writes no shape and reports no relaxation") {
    val result = runShapesCaseAgainst(relaxed, "left-out", Seq(noShacl))
    assertNoDiagnostics(result)
  }

  test("a switch for a file that is not written changes nothing") {
    // The switch of the ontology, with the shapes graph alone: the shape and the report stay.
    assertDiagnostics(runShapesCase(relaxed, Seq(noOwl)), Warning -> GlobalDisjointnessRelaxed)
    // The switch of the shapes graph, with the ontology alone: the report stays.
    assertDiagnostics(translateCase(relaxed, "owl-only-no-shacl", "-g", "owl", noShacl),
      Warning -> GlobalDisjointnessRelaxed)
    // And each file alone with its own switch states nothing, so nothing was relaxed.
    assertNoDiagnostics(translateCase(relaxed, "owl-only-no-owl", "-g", "owl", noOwl))
  }
