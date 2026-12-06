package org.uml2semantics.utility

import munit.Assertions
import org.apache.jena.rdf.model.{Model, Resource}
import org.apache.jena.riot.{Lang, RDFDataMgr}
import org.apache.jena.shacl.vocabulary.SHACLM
import org.apache.jena.shacl.{ShaclValidator, Shapes}
import org.apache.jena.shared.PrefixMapping
import org.apache.jena.vocabulary.RDF

import java.io.{File, StringWriter}
import scala.jdk.CollectionConverters.*

/**
 * One result of validating a data graph against a shapes graph: the node that was checked, the
 * property it was checked on, and the kind of constraint it broke. All three are written as
 * prefixed names, `ex:Bob`, `ex:ssn` and `sh:MaxCountConstraintComponent`. The path is empty for a
 * result that is about the node itself.
 */
case class ValidationResult(focusNode: String, path: String, constraint: String)

object ShapesAssertions extends Assertions:

  /** The namespace of the examples in the SHACL specification, and so of the SHACL cases. */
  val ExampleNamespace = "http://example.com/ns#"

  private val resultPrefixes = PrefixMapping.Factory.create()
    .setNsPrefix("ex", ExampleNamespace)
    .setNsPrefix("sh", "http://www.w3.org/ns/shacl#")

  def loadGraph(file: File): Model = RDFDataMgr.loadModel(file.getPath)

  private def asTurtle(graph: Model): String =
    val writer = new StringWriter()
    RDFDataMgr.write(writer, graph, Lang.TURTLE)
    writer.toString

  /**
   * Asserts that two graphs hold the same triples, blank nodes matched by structure. Prefix
   * declarations are not triples and are not compared.
   */
  def assertGraphsEqual(generated: Model, expected: Model): Unit =
    if !generated.isIsomorphicWith(expected) then
      // The expected graph lends its prefixes, so that the two print alike and can be compared.
      generated.setNsPrefixes(expected)
      fail(s"The shapes graph is not the expected one.\n\nGenerated:\n${asTurtle(generated)}\n" +
        s"Expected:\n${asTurtle(expected)}")

  private def prefixed(resource: Resource): String =
    Option(resource).map(named => resultPrefixes.shortForm(named.toString)).getOrElse("")

  /**
   * Validates a data graph against a shapes graph and returns every result, in a fixed order. A
   * result that occurs twice is returned twice, so a case notices a node that is checked more
   * often than it should be.
   */
  def validate(shapesGraph: Model, dataGraph: Model): Seq[ValidationResult] =
    val report = ShaclValidator.get().validate(Shapes.parse(shapesGraph.getGraph), dataGraph.getGraph).getModel
    report.listSubjectsWithProperty(RDF.`type`, SHACLM.ValidationResult).asScala.toSeq.map(result =>
      ValidationResult(
        prefixed(result.getPropertyResourceValue(SHACLM.focusNode)),
        prefixed(result.getPropertyResourceValue(SHACLM.resultPath)),
        prefixed(result.getPropertyResourceValue(SHACLM.sourceConstraintComponent)))
    ).sortBy(_.toString)
