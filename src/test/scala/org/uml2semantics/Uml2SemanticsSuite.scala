package org.uml2semantics

import munit.FunSuite
import org.semanticweb.owlapi.model.OWLOntology
import org.uml2semantics.diagnostics.{Diagnostic, DiagnosticCode, DiagnosticSeverity}
import org.uml2semantics.model.PrefixNamespace
import org.uml2semantics.model.cache.{AttributeCache, AttributeIdentityCache, ClassCache, ClassIdentityCache, EnumerationCache}
import org.uml2semantics.utility.OntologyAssertions

import java.io.File

/**
 * Base suite for everything that drives a translation.
 *
 * It owns two things that every suite needs and no suite should repeat: resetting the global model
 * caches between tests, and the convention that binds a *case* on disk to a test. Centralising the
 * reset means a cache added to the model later is reset everywhere at once, rather than being
 * forgotten in whichever suites were written before it existed.
 */
abstract class Uml2SemanticsSuite extends FunSuite:

  /** Every case is translated under the same ontology IRI and prefix, so goldens are comparable. */
  protected val ontologyIRI = "https://uml2semantics.com/test/ontology"
  protected val ontologyPrefixIRI = "https://uml2semantics.com/test/ontology/"
  protected val ontologyPrefix = s"t:$ontologyPrefixIRI"

  protected val casesRoot = new File("src/test/resources/cases")
  protected val outputRoot = new File("test-output/cases")

  override def beforeEach(context: BeforeEach): Unit =
    ClassIdentityCache.clear()
    ClassCache.clear()
    AttributeIdentityCache.clear()
    AttributeCache.clear()
    EnumerationCache.clear()
    PrefixNamespace.clear()

  /** The file of a case with the given ending: `<case>.ofn` for `ofn`. */
  protected def caseFile(caseName: String, ending: String): File =
    val casePath = new File(casesRoot, caseName)
    new File(casePath.getParentFile, s"${casePath.getName}.$ending")

  /**
   * The input of a case, as command line arguments. Whichever of `<case>.classes.tsv`,
   * `<case>.attributes.tsv`, `<case>.enumerations.tsv`, `<case>.enumeration-values.tsv` and
   * `<case>.xml`, an XMI file, exist are passed. A case with both an XMI file and TSV files
   * combines the two sources.
   */
  protected def inputArgumentsOf(caseName: String): Seq[String] =
    val inputFiles = Seq("-c" -> "classes.tsv", "-a" -> "attributes.tsv", "-e" -> "enumerations.tsv",
      "-n" -> "enumeration-values.tsv", "-m" -> "xml").map((flag, ending) => flag -> caseFile(caseName, ending))
    val existingFiles = inputFiles.filter((_, file) => file.exists())
    assert(existingFiles.nonEmpty, s"Case '$caseName' has no input file; expected at least one of " +
      inputFiles.map((_, file) => file.getPath).mkString(", "))
    existingFiles.flatMap((flag, file) => Seq(flag, file.getPath))

  /**
   * Runs one case and asserts its ontology matches its golden.
   *
   * `caseName` is a path under `src/test/resources/cases`, e.g. `tsv/multiplicity/exact-one`. Its
   * input is what `inputArgumentsOf` finds, and the golden is `<case>.ofn`. The translation goes
   * through argument parsing, so cases exercise the CLI surface rather than assuming it.
   *
   * Returns the result so a case can go on to assert the diagnostics it expects.
   */
  protected def runCase(caseName: String,
                        extraArguments: Seq[String] = Seq.empty,
                        prefix: String = ontologyPrefix): TranslationResult =
    val inputArguments = inputArgumentsOf(caseName)
    val golden = caseFile(caseName, "ofn")
    assert(golden.exists(), s"Case '$caseName' has no golden; expected $golden")

    // -o takes a name, and the tool adds the extension of each file it writes.
    val output = new File(outputRoot, caseName)
    output.getParentFile.mkdirs()

    val arguments =
      Seq("-i", ontologyIRI, "-p", prefix, "-o", output.getPath) ++ inputArguments ++ extraArguments

    val result = translateFromArguments(arguments).getOrElse(
      fail(s"Case '$caseName': arguments could not be parsed: ${arguments.mkString(" ")}"))

    val ontologyFile = result.owlOntologyFile.getOrElse(
      fail(s"Case '$caseName' wrote no ontology: ${result.errors.mkString("\n")}"))

    OntologyAssertions.assertOntologiesEqual(
      OntologyAssertions.loadOntology(ontologyFile),
      OntologyAssertions.loadOntology(golden))

    result

  /**
   * Asserts the exact set of diagnostics a case produced, as severity/code pairs. Exact rather than
   * containment, so a case notices diagnostics nobody asked for. Messages are never matched, so
   * their wording stays free to improve.
   */
  protected def assertDiagnostics(result: TranslationResult,
                                  expected: (DiagnosticSeverity, DiagnosticCode)*): Unit =
    val actual = result.diagnostics.map(diagnostic => (diagnostic.severity, diagnostic.code))
    assertEquals(actual.sortBy(_.toString()), expected.toSeq.sortBy(_.toString()),
      s"Diagnostics did not match. Actual diagnostics were:\n${result.diagnostics.mkString("\n")}")

  /** Asserts a case produced a clean run. */
  protected def assertNoDiagnostics(result: TranslationResult): Unit =
    assertDiagnostics(result)
