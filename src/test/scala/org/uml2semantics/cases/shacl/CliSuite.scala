package org.uml2semantics.cases.shacl

import org.apache.jena.rdf.model.Model
import org.apache.jena.riot.RDFDataMgr
import org.apache.jena.shacl.vocabulary.SHACLM
import org.apache.jena.vocabulary.{OWL2, RDF}
import org.uml2semantics.diagnostics.DiagnosticCode.{OntologySaveFailed, OutputNameHasExtension, ShapesGraphSaveFailed}
import org.uml2semantics.diagnostics.DiagnosticSeverity.{Error, Warning}
import org.uml2semantics.{TranslationResult, Uml2SemanticsSuite, extensionOf, ontologyFileFor, shapesFileFor, shapesPrefixFor, translateFromArguments}

import java.io.File
import java.nio.file.Files

/**
 * Cases for the command line surface of what is written: what `-o` names, what `-g` selects, and
 * what `-s` names the shapes under. They follow the "Command line" section of
 * `docs/specs/shacl-shapes.md`.
 *
 * Of the shapes graph they ask that it is Turtle that can be read, that it declares its prefixes
 * (rule 2), that it names itself (rule 1), and where the shape of the one class is named (rule 4).
 * What a shape says is left to the other suites.
 */
class CliSuite extends Uml2SemanticsSuite:

  private val classesTsv = "src/test/resources/cases/shacl/cli/one-class.classes.tsv"
  private val outputDirectory = new File("test-output/cases/shacl/cli")

  /**
   * Translates the one-class fixture under the name `<outputName>` in a directory of its own,
   * emptied first so that a file left by an earlier run cannot stand in for one this run should
   * have written. Returns the directory, so a case can say which files it expects there.
   */
  private def translateTo(testDirectory: String, outputName: String,
                          extraArguments: String*): (File, Option[TranslationResult]) =
    val directory = new File(outputDirectory, testDirectory)
    directory.mkdirs()
    Option(directory.listFiles()).toSeq.flatten.foreach(_.delete())
    val arguments = Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", new File(directory, outputName).getPath) ++ extraArguments
    (directory, translateFromArguments(arguments))

  private def parsed(result: Option[TranslationResult]): TranslationResult =
    result.getOrElse(fail("Arguments should have parsed"))

  private def loadShapesGraph(file: File): Model = RDFDataMgr.loadModel(file.getPath)

  private def filesIn(directory: File): Set[String] =
    Option(directory.list()).toSeq.flatten.toSet

  /** Whether `shapesGraph` names itself `graphIRI`, and by no other IRI. */
  private def assertNamed(shapesGraph: Model, graphIRI: String): Unit =
    assertEquals(shapesGraph.listSubjectsWithProperty(RDF.`type`, OWL2.Ontology).toList.toArray.toSeq.map(_.toString),
      Seq(graphIRI))

  /** Whether the one class of the fixture, `Person`, has its shape at `shapeIRI`, and nowhere else. */
  private def assertShapeOfPersonAt(shapesGraph: Model, shapeIRI: String): Unit =
    assertEquals(shapesGraph.listSubjectsWithProperty(RDF.`type`, SHACLM.NodeShape).toList.toArray.toSeq.map(_.toString),
      Seq(shapeIRI))

  test("without -g the ontology and the shapes file are both written") {
    val (directory, result) = translateTo("default", "default")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, Some(new File(directory, "default.owl")))
    assertEquals(parsed(result).shaclShapesFile, Some(new File(directory, "default-shape.ttl")))
    assertEquals(filesIn(directory), Set("default.owl", "default-shape.ttl"))
    loadShapesGraph(parsed(result).shaclShapesFile.get)
  }

  test("-g owl,shacl writes the ontology and the shapes file") {
    val (directory, result) = translateTo("both", "both", "-g", "owl,shacl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, Some(new File(directory, "both.owl")))
    assertEquals(parsed(result).shaclShapesFile, Some(new File(directory, "both-shape.ttl")))
    assertEquals(filesIn(directory), Set("both.owl", "both-shape.ttl"))
  }

  test("-g shacl writes the shapes file only") {
    val (directory, result) = translateTo("shacl-only", "shacl-only", "-g", "shacl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, None)
    assertEquals(parsed(result).shaclShapesFile, Some(new File(directory, "shacl-only-shape.ttl")))
    assertEquals(filesIn(directory), Set("shacl-only-shape.ttl"))
    loadShapesGraph(parsed(result).shaclShapesFile.get)
  }

  test("-g owl writes the ontology only") {
    val (directory, result) = translateTo("owl-only", "owl-only", "-g", "owl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, Some(new File(directory, "owl-only.owl")))
    assertEquals(parsed(result).shaclShapesFile, None)
    assertEquals(filesIn(directory), Set("owl-only.owl"))
  }

  test("the values of -g are read in any case and any order") {
    val (directory, result) = translateTo("any-case", "any-case", "--generate", "SHACL,Owl")

    assertNoDiagnostics(parsed(result))
    assertEquals(filesIn(directory), Set("any-case.owl", "any-case-shape.ttl"))
  }

  test("a value of -g that is not listed fails argument parsing") {
    assertEquals(translateTo("invalid", "invalid", "-g", "owl,turtle")._2, None)
  }

  test("shex is not accepted yet") {
    assertEquals(translateTo("shex", "shex", "-g", "shex")._2, None)
  }

  test("the name of each file is made from the name given with -o") {
    assertEquals(ontologyFileFor("employer"), new File("employer.owl"))
    assertEquals(shapesFileFor("employer"), new File("employer-shape.ttl"))
    assertEquals(ontologyFileFor("out/employer"), new File("out/employer.owl"))
    assertEquals(shapesFileFor("out/employer"), new File("out/employer-shape.ttl"))
  }

  test("nothing is removed from the name, so a dot in it stays") {
    assertEquals(ontologyFileFor("employer.v2"), new File("employer.v2.owl"))
    assertEquals(shapesFileFor("employer.v2"), new File("employer.v2-shape.ttl"))
    assertEquals(ontologyFileFor("employer.owl"), new File("employer.owl.owl"))
    assertEquals(shapesFileFor("employer.owl"), new File("employer.owl-shape.ttl"))
  }

  test("a name that ends in an extension is used as it is, and reported") {
    val (directory, result) = translateTo("with-extension", "employer.owl")

    assertDiagnostics(parsed(result), Warning -> OutputNameHasExtension)
    assertEquals(filesIn(directory), Set("employer.owl.owl", "employer.owl-shape.ttl"))
    val message = parsed(result).warnings.head.message
    Seq("employer.owl.owl", "employer.owl-shape.ttl", new File(directory, "employer-shape.ttl").getPath)
      .foreach(expected => assert(message.contains(expected), s"'$expected' is not in: $message"))
  }

  test("the extensions that are reported are .owl, .rdf and .ttl, in any case") {
    assertEquals(extensionOf("employer.owl"), Some(".owl"))
    assertEquals(extensionOf("employer.rdf"), Some(".rdf"))
    assertEquals(extensionOf("out/employer.ttl"), Some(".ttl"))
    assertEquals(extensionOf("employer.OWL"), Some(".OWL"))
    assertEquals(extensionOf("employer"), None)
    assertEquals(extensionOf("employer.v2"), None)
    assertEquals(extensionOf("employer.owl.v2"), None)
    assertEquals(extensionOf("out.owl/employer"), None)
  }

  test("a name that ends in the extension of the shapes file is reported too") {
    val (directory, result) = translateTo("with-shapes-extension", "employer.TTL")

    assertDiagnostics(parsed(result), Warning -> OutputNameHasExtension)
    assertEquals(filesIn(directory), Set("employer.TTL.owl", "employer.TTL-shape.ttl"))
  }

  test("a name that ends in any other extension is not reported") {
    val (directory, result) = translateTo("with-other-extension", "employer.v2")

    assertNoDiagnostics(parsed(result))
    assertEquals(filesIn(directory), Set("employer.v2.owl", "employer.v2-shape.ttl"))
  }

  test("the report of a name that ends in an extension names only the files -g selects") {
    val (directory, result) = translateTo("with-extension-owl-only", "employer.owl", "-g", "owl")

    assertDiagnostics(parsed(result), Warning -> OutputNameHasExtension)
    assertEquals(filesIn(directory), Set("employer.owl.owl"))
    val message = parsed(result).warnings.head.message
    assert(message.contains("employer.owl.owl is written"), message)
    assert(!message.contains("employer.owl-shape.ttl"), message)
  }

  test("--output is the long form of -o") {
    val directory = new File(outputDirectory, "long-form")
    directory.mkdirs()
    Option(directory.listFiles()).toSeq.flatten.foreach(_.delete())

    val result = parsed(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "--output", new File(directory, "long-form").getPath)))

    assertNoDiagnostics(result)
    assertEquals(filesIn(directory), Set("long-form.owl", "long-form-shape.ttl"))
  }

  test("--ontology, the long form of -o in earlier versions, fails argument parsing") {
    assertEquals(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "--ontology", new File(outputDirectory, "earlier/earlier.owl").getPath)), None)
  }

  test("--no-global-disjointness, the name of --no-owl-global-disjointness in earlier versions, fails argument parsing") {
    assertEquals(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", new File(outputDirectory, "earlier-switch/earlier-switch").getPath, "--no-global-disjointness")), None)
  }

  test("-o is required, whatever -g selects") {
    assertEquals(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-g", "shacl")), None)
  }

  test("a name that is empty or names a directory fails argument parsing") {
    assertEquals(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", "")), None)
    assertEquals(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", s"$outputDirectory/")), None)
  }

  test("the shapes file declares the SHACL prefixes and the ontology prefix") {
    val (_, result) = translateTo("prefixes", "prefixes", "-g", "shacl")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertEquals(shapesGraph.getNsPrefixURI("sh"), "http://www.w3.org/ns/shacl#")
    assertEquals(shapesGraph.getNsPrefixURI("rdf"), "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
    assertEquals(shapesGraph.getNsPrefixURI("rdfs"), "http://www.w3.org/2000/01/rdf-schema#")
    assertEquals(shapesGraph.getNsPrefixURI("xsd"), "http://www.w3.org/2001/XMLSchema#")
    assertEquals(shapesGraph.getNsPrefixURI("owl"), "http://www.w3.org/2002/07/owl#")
    assertEquals(shapesGraph.getNsPrefixURI("t"), ontologyPrefixIRI)
  }

  test("the shapes prefix is made from the ontology prefix, ending as it ends") {
    assertEquals(shapesPrefixFor("emp:http://example.com/employer#"), "emp-shape:http://example.com/employer/shapes#")
    assertEquals(shapesPrefixFor("emp:http://example.com/employer/"), "emp-shape:http://example.com/employer/shapes/")
    assertEquals(shapesPrefixFor("emp:http://example.com/employer"), "emp-shape:http://example.com/employer/shapes/")
  }

  test("without -s the shapes graph and its shapes are named under the prefix made from the ontology prefix") {
    val (_, result) = translateTo("shapes-prefix-default", "shapes-prefix-default", "-g", "shacl")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertNoDiagnostics(parsed(result))
    assertEquals(shapesGraph.getNsPrefixURI("t-shape"), s"${ontologyPrefixIRI}shapes/")
    assertNamed(shapesGraph, s"${ontologyPrefixIRI}shapes")
    assertShapeOfPersonAt(shapesGraph, s"${ontologyPrefixIRI}shapes/PersonShape")
  }

  test("-s gives the prefix the shapes graph and its shapes are named under") {
    val (_, result) = translateTo("shapes-prefix", "shapes-prefix",
      "-g", "shacl", "-s", "shp:http://example.org/shapes#")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertNoDiagnostics(parsed(result))
    assertEquals(shapesGraph.getNsPrefixURI("shp"), "http://example.org/shapes#")
    assertEquals(shapesGraph.getNsPrefixURI("t-shape"), null)
    assertNamed(shapesGraph, "http://example.org/shapes")
    assertShapeOfPersonAt(shapesGraph, "http://example.org/shapes#PersonShape")
  }

  test("--shapesPrefix is the long form of -s") {
    val (_, result) = translateTo("shapes-prefix-long-form", "shapes-prefix-long-form",
      "-g", "shacl", "--shapesPrefix", "shp:http://example.org/shapes/")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertNamed(shapesGraph, "http://example.org/shapes")
    assertShapeOfPersonAt(shapesGraph, "http://example.org/shapes/PersonShape")
  }

  test("a shapes prefix that ends in neither # nor / gets a / before the name of a shape") {
    val (_, result) = translateTo("shapes-prefix-no-ending", "shapes-prefix-no-ending",
      "-g", "shacl", "-s", "shp:http://example.org/shapes")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertNamed(shapesGraph, "http://example.org/shapes")
    assertShapeOfPersonAt(shapesGraph, "http://example.org/shapes/PersonShape")
  }

  test("a value of -s without a name or without an IRI fails argument parsing") {
    assertEquals(translateTo("shapes-prefix-invalid", "no-colon", "-s", "shapes")._2, None)
    assertEquals(translateTo("shapes-prefix-invalid", "no-name", "-s", ":http://example.org/shapes#")._2, None)
    assertEquals(translateTo("shapes-prefix-invalid", "no-iri", "-s", "shp:")._2, None)
  }

  test("-s has no effect when the shapes graph is not written") {
    val (directory, result) = translateTo("shapes-prefix-owl-only", "shapes-prefix-owl-only",
      "-g", "owl", "-s", "shp:http://example.org/shapes#")

    assertNoDiagnostics(parsed(result))
    assertEquals(filesIn(directory), Set("shapes-prefix-owl-only.owl"))
  }

  test("the shapes file declares a prefix given with -x, without losing the SHACL prefixes") {
    val (_, result) = translateTo("extra-prefix", "extra-prefix",
      "-g", "shacl", "-x", "dct:http://purl.org/dc/terms/")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertEquals(shapesGraph.getNsPrefixURI("dct"), "http://purl.org/dc/terms/")
    assertEquals(shapesGraph.getNsPrefixURI("xsd"), "http://www.w3.org/2001/XMLSchema#")
    assertEquals(shapesGraph.getNsPrefixURI("sh"), "http://www.w3.org/ns/shacl#")
  }

  /** A regular file where the output directory should be, so nothing can be written below it. */
  private def blocker: File =
    val file = new File(outputDirectory, "blocker")
    outputDirectory.mkdirs()
    if !file.exists() then Files.createFile(file.toPath)
    file

  test("a shapes file that cannot be written is reported, not thrown") {
    val result = parsed(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", new File(blocker, "unwritable").getPath, "-g", "shacl")))

    assertDiagnostics(result, Error -> ShapesGraphSaveFailed)
    assertEquals(result.shaclShapesFile, None)
  }

  test("when neither file can be written, each is reported") {
    val result = parsed(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", new File(blocker, "unwritable").getPath)))

    assertDiagnostics(result, Error -> OntologySaveFailed, Error -> ShapesGraphSaveFailed)
    assertEquals(result.owlOntologyFile, None)
    assertEquals(result.shaclShapesFile, None)
  }
