package org.uml2semantics.cases.shacl

import org.uml2semantics.utility.ShapesAssertions
import org.uml2semantics.utility.ValidationResult
import org.uml2semantics.{TranslationResult, Uml2SemanticsSuite, translateFromArguments}

import java.io.File

/**
 * Base suite for the cases that look at shapes, as laid out under "Test cases" in
 * `docs/specs/shacl-shapes.md`.
 *
 * A case has the usual input files and two more. `<case>.shapes.ttl` is the golden: the shapes
 * graph the rules predict, written by hand. `<case>.data.ttl`, where a case has one, is a data
 * graph that is validated against what the tool wrote. The golden shows that the tool writes what
 * was predicted, and the data graph that the prediction means what the diagram means.
 */
abstract class ShapesSuite extends Uml2SemanticsSuite:

  /** Cases use the namespace of the examples in the SHACL specification, so paths read as theirs do. */
  protected val examplePrefix = s"ex:${ShapesAssertions.ExampleNamespace}"

  /**
   * Sets the shapes prefix to the ontology prefix, so that a shape is named beside its class, as
   * `ex:PersonShape` is in the examples of the SHACL specification. Without it the shapes of a
   * case are named under the prefix made from the ontology prefix, `ex-shape:`.
   */
  protected val shapesBesideClasses: Seq[String] = Seq("-s", examplePrefix)

  /**
   * Runs one case, writing the shapes graph only, and asserts that it matches the golden
   * `<case>.shapes.ttl`. Returns the result, so that a case can go on to assert its diagnostics and
   * to validate its data graph.
   */
  protected def runShapesCase(caseName: String, extraArguments: Seq[String] = Seq.empty): TranslationResult =
    runShapesCaseAgainst(caseFile(caseName, "shapes.ttl"), caseName, extraArguments)

  /**
   * As `runShapesCase`, for a case whose shapes graph depends on the arguments it is run with:
   * `goldenName` chooses the golden `<case>.<goldenName>.shapes.ttl`.
   */
  protected def runShapesCaseAgainst(caseName: String, goldenName: String,
                                     extraArguments: Seq[String]): TranslationResult =
    runShapesCaseAgainst(caseFile(caseName, s"$goldenName.shapes.ttl"), caseName, extraArguments)

  private def runShapesCaseAgainst(golden: File, caseName: String, extraArguments: Seq[String]): TranslationResult =
    assert(golden.exists(), s"Case '$caseName' has no golden; expected $golden")

    val output = new File(outputRoot, caseName)
    output.getParentFile.mkdirs()
    val arguments = Seq("-i", ontologyIRI, "-p", examplePrefix, "-g", "shacl", "-o", output.getPath) ++
      inputArgumentsOf(caseName) ++ extraArguments

    val result = translateFromArguments(arguments).getOrElse(
      fail(s"Case '$caseName': arguments could not be parsed: ${arguments.mkString(" ")}"))
    ShapesAssertions.assertGraphsEqual(ShapesAssertions.loadGraph(shapesFileOf(caseName, result)),
      ShapesAssertions.loadGraph(golden))
    result

  private def shapesFileOf(caseName: String, result: TranslationResult): File =
    result.shaclShapesFile.getOrElse(
      fail(s"Case '$caseName' wrote no shapes graph: ${result.errors.mkString("\n")}"))

  /**
   * Validates `<case>.data.ttl` against the shapes graph the case wrote and asserts the exact
   * results, each as focus node, path and constraint component in prefixed form:
   * `("ex:Bob", "ex:ssn", "sh:MaxCountConstraintComponent")`. No results means the data conforms.
   */
  protected def assertValidationResults(caseName: String, result: TranslationResult,
                                        expected: (String, String, String)*): Unit =
    assertValidationResultsOf(caseName, "data", result, expected*)

  /**
   * As `assertValidationResults`, for a case with more than one data graph: `dataName` chooses
   * `<case>.<dataName>.ttl`. The same shapes graph is then seen to give its results for each.
   */
  protected def assertValidationResultsOf(caseName: String, dataName: String, result: TranslationResult,
                                          expected: (String, String, String)*): Unit =
    val data = caseFile(caseName, s"$dataName.ttl")
    assert(data.exists(), s"Case '$caseName' has no data graph; expected $data")
    val actual = ShapesAssertions.validate(ShapesAssertions.loadGraph(shapesFileOf(caseName, result)),
      ShapesAssertions.loadGraph(data))
    assertEquals(actual, expected.map(ValidationResult.apply).sortBy(_.toString),
      s"Validating $data did not give the expected results.")
