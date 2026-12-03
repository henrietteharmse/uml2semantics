package org.uml2semantics.cases.shacl

import org.apache.jena.rdf.model.Model
import org.apache.jena.riot.RDFDataMgr
import org.uml2semantics.diagnostics.DiagnosticCode.ShapesGraphSaveFailed
import org.uml2semantics.diagnostics.DiagnosticSeverity.Error
import org.uml2semantics.{TranslationResult, Uml2SemanticsSuite, shapesFileFor, translateFromArguments}

import java.io.File
import java.nio.file.Files

/**
 * Cases for the command line surface of SHACL generation: what `-g` selects and what the shapes
 * file is called. They follow the "Command line" section of `docs/specs/shacl-shapes.md`.
 *
 * None of them looks at shapes. They only ask that the shapes file is Turtle that can be read, and
 * that it declares its prefixes (rule 2), so they hold whatever the later layers write into it.
 */
class CliSuite extends Uml2SemanticsSuite:

  private val classesTsv = "src/test/resources/cases/shacl/cli/one-class.classes.tsv"
  private val outputDirectory = new File("test-output/cases/shacl/cli")

  /**
   * Translates the one-class fixture to `<outputName>` in a directory of its own, emptied first so
   * that a file left by an earlier run cannot stand in for one this run should have written.
   */
  private def translateTo(testDirectory: String, outputName: String,
                          extraArguments: String*): (File, Option[TranslationResult]) =
    val directory = new File(outputDirectory, testDirectory)
    directory.mkdirs()
    Option(directory.listFiles()).toSeq.flatten.foreach(_.delete())
    val ontologyFile = new File(directory, outputName)
    val arguments = Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", ontologyFile.getPath) ++ extraArguments
    (ontologyFile, translateFromArguments(arguments))

  private def parsed(result: Option[TranslationResult]): TranslationResult =
    result.getOrElse(fail("Arguments should have parsed"))

  private def loadShapesGraph(file: File): Model = RDFDataMgr.loadModel(file.getPath)

  test("without -g only the ontology is written") {
    val (ontologyFile, result) = translateTo("default", "default.owl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, Some(ontologyFile))
    assertEquals(parsed(result).shaclShapesFile, None)
    assert(ontologyFile.exists(), "The ontology should have been written")
    assert(!shapesFileFor(ontologyFile).exists(), "No shapes file should have been written")
  }

  test("-g owl,shacl writes the ontology and the shapes file") {
    val (ontologyFile, result) = translateTo("both", "both.owl", "-g", "owl,shacl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, Some(ontologyFile))
    assertEquals(parsed(result).shaclShapesFile, Some(new File(ontologyFile.getParentFile, "both-shape.ttl")))
    assert(ontologyFile.exists(), "The ontology should have been written")
    loadShapesGraph(parsed(result).shaclShapesFile.get)
  }

  test("-g shacl writes the shapes file only, still named after -o") {
    val (ontologyFile, result) = translateTo("shacl-only", "shacl-only.owl", "-g", "shacl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, None)
    assertEquals(parsed(result).shaclShapesFile,
      Some(new File(ontologyFile.getParentFile, "shacl-only-shape.ttl")))
    assert(!ontologyFile.exists(), "No ontology should have been written")
    loadShapesGraph(parsed(result).shaclShapesFile.get)
  }

  test("-g owl writes the ontology only") {
    val (ontologyFile, result) = translateTo("owl-only", "owl-only.owl", "-g", "owl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, Some(ontologyFile))
    assertEquals(parsed(result).shaclShapesFile, None)
    assert(!shapesFileFor(ontologyFile).exists(), "No shapes file should have been written")
  }

  test("the values of -g are read in any case and any order") {
    val (ontologyFile, result) = translateTo("any-case", "any-case.owl", "--generate", "SHACL,Owl")

    assertNoDiagnostics(parsed(result))
    assertEquals(parsed(result).owlOntologyFile, Some(ontologyFile))
    assertEquals(parsed(result).shaclShapesFile, Some(shapesFileFor(ontologyFile)))
  }

  test("a value of -g that is not listed fails argument parsing") {
    assertEquals(translateTo("invalid", "invalid.owl", "-g", "owl,turtle")._2, None)
  }

  test("shex is not accepted yet") {
    assertEquals(translateTo("shex", "shex.owl", "-g", "shex")._2, None)
  }

  test("the shapes file takes the place of the last extension, whatever it is") {
    assertEquals(shapesFileFor(new File("out/employer.owl")), new File("out/employer-shape.ttl"))
    assertEquals(shapesFileFor(new File("employer.rdf")), new File("employer-shape.ttl"))
    assertEquals(shapesFileFor(new File("employer")), new File("employer-shape.ttl"))
    assertEquals(shapesFileFor(new File("employer.v2.owl")), new File("employer.v2-shape.ttl"))
  }

  test("a leading dot does not start an extension") {
    assertEquals(shapesFileFor(new File("out/.employer")), new File("out/.employer-shape.ttl"))
  }

  test("the shapes file is named after an ontology file with another extension") {
    val (ontologyFile, result) = translateTo("rdf-extension", "employer.rdf", "-g", "owl,shacl")

    assertEquals(parsed(result).shaclShapesFile, Some(new File(ontologyFile.getParentFile, "employer-shape.ttl")))
    assert(parsed(result).shaclShapesFile.get.exists(), "The shapes file should have been written")
  }

  test("the shapes file declares the SHACL prefixes and the ontology prefix") {
    val (_, result) = translateTo("prefixes", "prefixes.owl", "-g", "shacl")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertEquals(shapesGraph.getNsPrefixURI("sh"), "http://www.w3.org/ns/shacl#")
    assertEquals(shapesGraph.getNsPrefixURI("rdf"), "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
    assertEquals(shapesGraph.getNsPrefixURI("rdfs"), "http://www.w3.org/2000/01/rdf-schema#")
    assertEquals(shapesGraph.getNsPrefixURI("xsd"), "http://www.w3.org/2001/XMLSchema#")
    assertEquals(shapesGraph.getNsPrefixURI("t"), ontologyPrefixIRI)
  }

  test("the shapes file declares a prefix given with -x, without losing the SHACL prefixes") {
    val (_, result) = translateTo("extra-prefix", "extra-prefix.owl",
      "-g", "shacl", "-x", "dct:http://purl.org/dc/terms/")
    val shapesGraph = loadShapesGraph(parsed(result).shaclShapesFile.get)

    assertEquals(shapesGraph.getNsPrefixURI("dct"), "http://purl.org/dc/terms/")
    assertEquals(shapesGraph.getNsPrefixURI("xsd"), "http://www.w3.org/2001/XMLSchema#")
    assertEquals(shapesGraph.getNsPrefixURI("sh"), "http://www.w3.org/ns/shacl#")
  }

  test("a shapes file that cannot be written is reported, not thrown") {
    // A regular file where the output directory should be, so nothing can be written below it.
    val blocker = new File(outputDirectory, "blocker")
    outputDirectory.mkdirs()
    if !blocker.exists() then Files.createFile(blocker.toPath)

    val result = parsed(translateFromArguments(Seq("-i", ontologyIRI, "-p", ontologyPrefix, "-c", classesTsv,
      "-o", new File(blocker, "unwritable.owl").getPath, "-g", "shacl")))

    assertDiagnostics(result, Error -> ShapesGraphSaveFailed)
    assertEquals(result.shaclShapesFile, None)
  }
